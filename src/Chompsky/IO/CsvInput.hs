{-# LANGUAGE OverloadedStrings #-}

{- | CSV input parsing for two-column files with @id@ and @text@ columns.

Files are read one chunk at a time, so memory stays flat however long the file is.
A leading UTF-8 byte-order mark (as Excel writes it) is dropped, so it cannot hide the first header name.
A bad header or row throws 'ChompskyError' naming the row.
-}
module Chompsky.IO.CsvInput
    ( streamInputCsv
    , readInputCsv
    , readInputCsvLimit
    ) where

import Control.Exception (throwIO)
import Control.Monad (when)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Csv.Incremental (HeaderParser (..), Parser (..), decodeByName)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import System.IO (IOMode (..), withBinaryFile)

import Chompsky.Types (ChompskyError (..), InputRow (..))

data RowLimit = AllRows | FirstRows Int

-- | Whether the walk goes on, and the number of the next row if it does.
data Walk = Continue Int | Reached

chunkSize :: Int
chunkSize = 65_536

{- | Feed each row to @onRow@ in order.
@onBytes@ gets the size of every chunk read, so the sizes add up to the file's size.
-}
streamInputCsv :: FilePath -> (Int -> IO ()) -> (InputRow -> IO ()) -> IO ()
streamInputCsv path = walkCsv path AllRows

-- | Every row of the file, in order.
readInputCsv :: FilePath -> IO [InputRow]
readInputCsv path = collectRows path AllRows

{- | Like 'readInputCsv' but returns at most @n@ rows, and stops reading there,
so a bad row past the limit is not reported.
-}
readInputCsvLimit :: FilePath -> Int -> IO [InputRow]
readInputCsvLimit path n = collectRows path (FirstRows n)

collectRows :: FilePath -> RowLimit -> IO [InputRow]
collectRows path limit = do
    rowsRef <- newIORef []
    walkCsv path limit (\_ -> pure ()) (\row -> modifyIORef' rowsRef (row :))
    reverse <$> readIORef rowsRef

walkCsv :: FilePath -> RowLimit -> (Int -> IO ()) -> (InputRow -> IO ()) -> IO ()
walkCsv path limit onBytes onRow = withBinaryFile path ReadMode $ \h -> do
    quotesRef <- newIORef (0 :: Int)
    let readChunk = do
            chunk <- B.hGetSome h chunkSize
            onBytes (B.length chunk)
            modifyIORef' quotesRef (+ BC.count '"' chunk)
            pure chunk
        readFirst = (\c -> fromMaybe c (B.stripPrefix "\xEF\xBB\xBF" c)) <$> readChunk
        header next = \case
            FailH _ err -> failWith err
            PartialH k -> next >>= header readChunk . k
            DoneH _ parser -> records 1 parser
        records n = \case
            Fail _ err -> failWith ("row " <> show n <> ": " <> err)
            Many rs k ->
                rows n rs >>= \case
                    Continue n' -> readChunk >>= records n' . k
                    Reached -> pure ()
            Done rs ->
                rows n rs >>= \case
                    Continue _ -> requireClosedQuotes
                    Reached -> pure ()
        rows n _ | reached n = pure Reached
        rows n [] = pure (Continue n)
        rows n (Left err : _) = failWith ("row " <> show n <> ": " <> err)
        rows n (Right row : rest) = onRow row >> rows (n + 1) rest
        reached n = case limit of
            AllRows -> False
            FirstRows m -> n > m
        -- cassava closes a field still open at end of input without complaint.
        -- A valid file's quotes come in pairs, and cassava rejects a bare quote in an
        -- unquoted field, so an odd count means the last field never closed.
        requireClosedQuotes = do
            quotes <- readIORef quotesRef
            when (odd quotes) (failWith "unclosed quote at end of file")
    header readFirst decodeByName
    where
        failWith :: String -> IO a
        failWith err = throwIO (ChompskyError (path <> ": CSV parse error: " <> err))

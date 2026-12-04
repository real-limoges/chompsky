{-# LANGUAGE OverloadedStrings #-}

-- | CSV input parsing for two-column (id, text) files.
module Chompsky.IO.CsvInput
    ( streamInputCsv
    , countInputRows
    , readInputCsv
    , readInputCsvLimit
    ) where

import Control.Exception (throwIO)
import Data.ByteString.Lazy qualified as BL
import Data.Csv.Streaming (Records (..))
import Data.Csv.Streaming qualified as CsvS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)

import Chompsky.Types (ChompskyError (..), InputRow (..))

{- | Feed each row of the file to @action@, in order, reading lazily so memory
stays flat however long the file is. Expects columns @id@ and @text@. A
leading UTF-8 byte-order mark (as written by Excel) is dropped, so it cannot
hide the first header name. Throws 'ChompskyError' on a bad header or row,
naming the row.
-}
streamInputCsv :: FilePath -> (InputRow -> IO ()) -> IO ()
streamInputCsv path action = decodeRows path >>= walkRows path action

decodeRows :: FilePath -> IO (Records InputRow)
decodeRows path = do
    bs <- BL.readFile path
    let withoutBom = fromMaybe bs (BL.stripPrefix "\xEF\xBB\xBF" bs)
    case CsvS.decodeByName withoutBom of
        Left err -> throwIO (parseError path err)
        Right (_, records) -> pure records

walkRows :: FilePath -> (InputRow -> IO ()) -> Records InputRow -> IO ()
walkRows path action = go (1 :: Int)
    where
        go _ (Nil Nothing _) = pure ()
        go n (Nil (Just err) _) = throwIO (parseError path ("row " <> show n <> ": " <> err))
        go n (Cons (Left err) _) = throwIO (parseError path ("row " <> show n <> ": " <> err))
        go n (Cons (Right row) rest) = action row >> go (n + 1) rest

parseError :: FilePath -> String -> ChompskyError
parseError path err = ChompskyError (path <> ": CSV parse error: " <> err)

-- | The first @n@ records; the rest of the file is never decoded.
takeRecords :: Int -> Records a -> Records a
takeRecords n (Cons r rest) | n > 0 = Cons r (takeRecords (n - 1) rest)
takeRecords _ end@(Nil _ _) = end
takeRecords _ (Cons _ _) = Nil Nothing BL.empty

-- | Number of rows in the file, read the same way as 'streamInputCsv'.
countInputRows :: FilePath -> IO Int
countInputRows path = do
    counter <- newIORef 0
    streamInputCsv path (\_ -> modifyIORef' counter (+ 1))
    readIORef counter

-- | Every row of the file, in order.
readInputCsv :: FilePath -> IO [InputRow]
readInputCsv path = decodeRows path >>= collectRows path

{- | Like 'readInputCsv' but returns at most @n@ rows, and stops reading there,
so a bad row past the limit is not reported.
-}
readInputCsvLimit :: FilePath -> Int -> IO [InputRow]
readInputCsvLimit path n = decodeRows path >>= collectRows path . takeRecords n

collectRows :: FilePath -> Records InputRow -> IO [InputRow]
collectRows path records = do
    rowsRef <- newIORef []
    walkRows path (\row -> modifyIORef' rowsRef (row :)) records
    reverse <$> readIORef rowsRef

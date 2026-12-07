{-# LANGUAGE StrictData #-}

{- | Row processor that runs batches of rows in parallel and hands results back in input order.

Rows are gathered into batches of 'rowsPerWorker' per capability, so memory stays flat.
Each result is fully evaluated on a worker, and the callback runs only on the calling thread.
Scanner entries are built once, up front.
-}
module Chompsky.IO.Workers
    ( processStreaming
    ) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (mapConcurrently)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (zipWithM_)
import Data.IORef (newIORef, readIORef, writeIORef)

import Chompsky.Config (AppConfig (..), abbreviationConfig, boilerplateConfig, parserSpecs)
import Chompsky.Pipeline (ProcessResult, processRemarkPureWith)
import Chompsky.Pipeline.Parser (allEntries)
import Chompsky.Types (InputRow (..))

-- | Rows gathered so far, newest first, with their count.
data Batch = Batch Int [InputRow]

rowsPerWorker :: Int
rowsPerWorker = 64

-- | Feed rows from @producer@ through the pipeline, handing each result to @callback@ in input order.
processStreaming ::
    AppConfig ->
    ((InputRow -> IO ()) -> IO ()) ->
    (InputRow -> ProcessResult -> IO ()) ->
    IO ()
processStreaming cfg producer callback = do
    workers <- getNumCapabilities
    pending <- newIORef (Batch 0 [])
    let entries = allEntries (parserSpecs cfg)
        process =
            processRemarkPureWith (triageConfig cfg) (abbreviationConfig cfg) (boilerplateConfig cfg) entries
                . rowText
        runBatch newestFirst = do
            let rows = reverse newestFirst
            results <- concat <$> mapConcurrently (evaluate . force . map process) (chunksOf rowsPerWorker rows)
            zipWithM_ callback rows results
    producer $ \row -> do
        Batch n rows <- readIORef pending
        if n + 1 == rowsPerWorker * workers
            then writeIORef pending (Batch 0 []) >> runBatch (row : rows)
            else writeIORef pending (Batch (n + 1) (row : rows))
    Batch _ rows <- readIORef pending
    runBatch rows

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (h, t) = splitAt n xs in h : chunksOf n t

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData #-}

-- | Brick-based terminal UI for the backfill command.
module Chompsky.TUI
    ( runTUI
    , formatSummary
    , withLineBuffering
    ) where

import Brick (App (..), BrickEvent (..), EventM, Widget, customMain, halt, modify, neverShowCursor)
import Brick.AttrMap (attrMap)
import Brick.BChan (newBChan, writeBChan)
import Brick.Widgets.Border (borderWithLabel, hBorder)
import Brick.Widgets.Core (Padding (..), hBox, padLeft, str, vBox)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (TChan, atomically, readTChan)
import Control.Exception (bracket)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (gets)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Graphics.Vty qualified as V
import System.IO (BufferMode (..), hGetBuffering, hSetBuffering, stderr, stdout)

import Chompsky.TUI.State
    ( Phase (..)
    , TUIState (..)
    , initialState
    , updateState
    )
import Chompsky.TUI.Widgets (formatElapsed, formatEta, formatPct, formatRate, progressBar)
import Chompsky.Types (BackfillEvent (..))

type Name = ()

data TUIEvent
    = TUIBackfillEvent BackfillEvent
    | Tick Progress

app :: App TUIState TUIEvent Name
app =
    App
        { appDraw = drawUI
        , appChooseCursor = neverShowCursor
        , appHandleEvent = handleEvent
        , appStartEvent = pure ()
        , appAttrMap = const (attrMap V.defAttr [])
        }

drawUI :: TUIState -> [Widget Name]
drawUI st = [ui]
    where
        phase = tsPhase st
        processed = tsProcessed st
        total = tsTotal st
        flagged = tsFlagged st
        elapsed = tsElapsedSecs st

        phaseLabel = case phase of
            Fetching -> "Fetching"
            Processing -> "Processing"
            Done -> "Done"
            Failed _ -> "Failed"

        barWidth = 38

        confStr =
            "H:"
                <> show (pgHigh prog)
                <> "  M:"
                <> show (pgMedium prog)
                <> "  L:"
                <> show (pgLow prog)

        ui =
            borderWithLabel (str " chompsky ") $
                vBox
                    [ hBox [str "Phase    ", str phaseLabel]
                    , hBorder
                    , progressBar barWidth processed total
                    , hBox
                        [ str (show processed <> "/" <> show total)
                        , padLeft Max (str (formatElapsed elapsed))
                        ]
                    , hBorder
                    , hBox [str "Rate     ", str (formatRate processed elapsed)]
                    , hBox [str "ETA      ", str (formatEta total processed elapsed)]
                    , hBorder
                    , hBox [str "Flagged  ", str (show flagged <> " (" <> formatPct flagged processed <> ")")]
                    , hBox [str "Conf.    ", str confStr]
                    , hBorder
                    , str "q  quit    ctrl+c  quit"
                    ]

handleEvent :: BrickEvent Name TUIEvent -> EventM Name TUIState ()
handleEvent ev = case ev of
    AppEvent (Tick p) -> do
        now <- liftIO getCurrentTime
        modify (updateState now bev)
    AppEvent Tick -> do
        now <- liftIO getCurrentTime
        modify $ \s -> case tsStartTime s of
            Nothing -> s
            Just t ->
                let elapsed = realToFrac (diffUTCTime now t) :: Double
                 in s {tsElapsedSecs = elapsed}
    VtyEvent (V.EvKey V.KEsc _) -> halt
    VtyEvent (V.EvKey (V.KChar 'q') _) -> halttsHighConftsHighConftsHighConf
    VtyEvent (V.EvKey (V.KChar 'c') [V.MCtrl]) -> halt
    _ -> pure ()

{- | Bridge events from the worker 'TChan' into Brick until the worker
finishes or fails, or the user quits, sampling @progressVar@ on every tick.
Returns the final state; the caller decides what to print and how to exit,
using 'tsFinished' and 'tsPhase'.
-}
runTUI :: TChan BackfillEvent -> TVar Progress -> IO TUIState
runTUI chan progessVar = do
    bchan <- newBChan 100
    withAsync (bridgeThread bchan) $ \_ ->
        withAsync (tickThread bchan) $ \_ ->
            let buildVty = VtyCP.mkVty V.defaultConfig
                initialVty <- buildVty
                customMain initialVty buildVty (Just bchan) app initialState
    where
        bridgeThread bc = do
            ev <- atomically (readTChan chan)
            writeBChan bc (TUIBackfillEvent ev)
            case ev of
                BackfillFinished _ -> pure ()
                BackfillFailed _ -> pure ()
                _ -> bridgeThread bc
        tickThread bc = do
            threadDelay 100_000
            p <- readTVarIO progressVar
            writeBChan bc Tick
            tickThread bc

-- | One-line summary printed after a successful backfill.
formatSummary :: TUIState -> String
formatSummary st =
    "Done. Processed "
        <> show (pgProgressed prog)
        <> " rows ("
        <> show (pgFlagged prog)
        <> " flagged) in "
        <> formatElapsed (tsElapsedSecs st)
        <> ", "
        <> formatRate (pgProcessed prog) (tsElapsedSecs st)
        <> " | Conf H:"
        <> show (pgHigh prog)
        <> " M:"
        <> show (pgMedium prog)
        <> " L:"
        <> show (pgLow prog)
        where
          prog = tsProgress st

-- | Run an action with stdout/stderr set to line-buffering, restoring on exit.
withLineBuffering :: IO a -> IO a
withLineBuffering action =
    bracket acquire restore (const action)
    where
        acquire = do
            outMode <- hGetBuffering stdout
            errMode <- hGetBuffering stderr
            hSetBuffering stdout LineBuffering
            hSetBuffering stderr LineBuffering
            pure (outMode, errMode)
        restore (outMode, errMode) = do
            hSetBuffering stdout outMode
            hSetBuffering stderr errMode

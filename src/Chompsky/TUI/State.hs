{-# LANGUAGE StrictData #-}

-- | TUI state type and pure state-transition function for backfill progress.
module Chompsky.TUI.State
    ( TUIState (..)
    , Phase (..)
    , initialState
    , updateState
    , sampleProgress
    ) where

import Data.Text (Text)
import Data.Time.Clock (UTCTime, diffUTCTime)

import Chompsky.Types (BackfillEvent (..), Progress (..), emptyProgress)

data Phase = Fetching | Processing | Done | Failed Text
    deriving (Show, Eq)

data TUIState = TUIState
    { tsTotalBytes :: Int
    , tsProgress :: Progress
    , tsStartTime :: Maybe UTCTime
    , tsElapsedSecs :: Double
    , tsPhase :: Phase
    , tsFinished :: Bool
    }

initialState :: TUIState
initialState =
    TUIState
        { tsTotalBytes = 0
        , tsProgress = emptyProgress
        , tsStartTime = Nothing
        , tsElapsedSecs = 0
        , tsPhase = Fetching
        , tsFinished = False
        }

-- | Apply a worker event; @now@ is read only on 'InputSized', as the start time.
updateState :: UTCTime -> BackfillEvent -> TUIState -> TUIState
updateState now ev st = case ev of
    InputSized n ->
        st
            { tsTotalBytes = n
            , tsPhase = Processing
            , tsStartTime = Just now
            }
    BackfillFinished final -> st {tsProgress = final, tsPhase = Done, tsFinished = True}
    BackfillFailed msg -> st {tsPhase = Failed msg, tsFinished = True}

-- | Take a progress sample on a tick, and the elapsed time with it.
sampleProgress :: UTCTime -> Progress -> TUIState -> TUIState
sampleProgress now p st =
    st
        { tsProgress = p
        , tsElapsedSecs = maybe (tsElapsedSecs st) (realToFrac . diffUTCTime now) (tsStartTime st)
        }

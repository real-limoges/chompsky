{-# LANGUAGE StrictData #-}

-- | TUI state type and pure state-transition function for backfill progress.
module Chompsky.TUI.State
    ( TUIState (..)
    , Phase (..)
    , initialState
    , updateState
    ) where

import Data.Text (Text)
import Data.Time.Clock (UTCTime)

import Chompsky.Types (BackfillEvent (..), Confidence (..), Progress (..))

data Phase = Fetching | Processing | Done | Failed Text
    deriving (Show, Eq)

data TUIState = TUIState
    { tsTotal :: Int
    , tsProgress :: Progress
    , tsStartTime :: Maybe UTCTime
    , tsElapsedSecs :: Double
    , tsPhase :: Phase
    , tsFinished :: Bool
    }

initialState :: TUIState
initialState =
    TUIState
        { tsTotal = 0
        , tsStartTime = Nothing
        , tsElapsedSecs = 0
        , tsPhase = Fetching
        , tsFinished = False
        }

-- | Pure state transition. `now` is only used for InputFetchDone to record start time.
updateState :: UTCTime -> BackfillEvent -> TUIState -> TUIState
updateState now ev st = case ev of
    InputFetchStarted -> st {tsPhase = Fetching}
    InputFetchDone n ->
        st
            { tsTotal = n
            , tsPhase = Processing
            , tsStartTime = Just now
            }
    BackfillFinished -> st {tsPhase = Done, tsFinished = True}
    BackfillFailed msg -> st {tsPhase = Failed msg, tsFinished = True}

-- | Take a proress sample on a ticket, and the elapsed time with it.
sampleProgress :: UTCTime -> Progress -> TUIState -> TUIState
sampleProgress now p st =
    st
        { tsProgress = p
        , tsElapsedSecs = maybe (tsElapsedSecs st) (realToFrac . diffUTCTime) (tsStartTime st)
        }

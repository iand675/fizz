{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Stopwatch
-- Description : Count-up timer component
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/stopwatch/stopwatch.go
--
-- A simple, flexible component for counting up.
-- The update frequency and output can be customized.

module Fizz.Bubbles.Stopwatch
  ( -- * Types
    Stopwatch
  , StopwatchMsg(..)

    -- * Construction
    -- | @GoRef bubbles/stopwatch/stopwatch.go:New
  , newStopwatch
    -- | @GoRef bubbles/stopwatch/stopwatch.go:NewWithInterval
  , newStopwatchWithInterval

    -- * Accessors
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Elapsed
  , elapsed
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Running
  , running

    -- * Modification
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Toggle
  , toggle
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Start
  , start
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Stop
  , stop
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Model.Reset
  , reset

    -- * Update
    -- | @GoRef bubbles/stopwatch/stopwatch.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/stopwatch/stopwatch.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Clock (NominalDiffTime)

-- | Stopwatch state
--
-- @GoRef bubbles/stopwatch/stopwatch.go:Model
data Stopwatch = Stopwatch
  { stopwatchElapsed  :: !NominalDiffTime
  , stopwatchInterval :: !NominalDiffTime
  , stopwatchRunning  :: !Bool
  } deriving (Show, Eq)

-- | Stopwatch messages
--
-- @GoRef bubbles/stopwatch/stopwatch.go:TickMsg
data StopwatchMsg
  = StopwatchTick !NominalDiffTime  -- ^ Time elapsed since last tick
  | StartStopwatch
  | StopStopwatch
  | ToggleStopwatch
  | ResetStopwatch
  deriving (Show, Eq)

-- | Create a new stopwatch with default interval (1 second)
newStopwatch :: Stopwatch
newStopwatch = newStopwatchWithInterval 1

-- | Create a new stopwatch with custom interval
newStopwatchWithInterval :: NominalDiffTime -> Stopwatch
newStopwatchWithInterval interval = Stopwatch
  { stopwatchElapsed = 0
  , stopwatchInterval = interval
  , stopwatchRunning = False
  }

-- | Get elapsed time
elapsed :: Stopwatch -> NominalDiffTime
elapsed = stopwatchElapsed

-- | Check if stopwatch is running
running :: Stopwatch -> Bool
running = stopwatchRunning

-- | Toggle stopwatch running state
toggle :: Stopwatch -> Stopwatch
toggle s = s { stopwatchRunning = not (stopwatchRunning s) }

-- | Start the stopwatch
start :: Stopwatch -> Stopwatch
start s = s { stopwatchRunning = True }

-- | Stop the stopwatch
stop :: Stopwatch -> Stopwatch
stop s = s { stopwatchRunning = False }

-- | Reset the stopwatch
reset :: Stopwatch -> Stopwatch
reset s = s { stopwatchElapsed = 0, stopwatchRunning = False }

-- | Update stopwatch state
update :: StopwatchMsg -> Stopwatch -> Stopwatch
update msg s = case msg of
  StopwatchTick dt
    | stopwatchRunning s -> s { stopwatchElapsed = stopwatchElapsed s + dt }
    | otherwise -> s
  StartStopwatch -> start s
  StopStopwatch -> stop s
  ToggleStopwatch -> toggle s
  ResetStopwatch -> reset s

-- | Render the stopwatch as MM:SS or HH:MM:SS
view :: Stopwatch -> ByteString
view s = BS8.pack $ formatDuration (stopwatchElapsed s)

-- | Format duration as time string
formatDuration :: NominalDiffTime -> String
formatDuration d =
  let totalSeconds = floor d :: Int
      hours = totalSeconds `div` 3600
      minutes = (totalSeconds `mod` 3600) `div` 60
      seconds = totalSeconds `mod` 60
  in if hours > 0
     then pad hours <> ":" <> pad minutes <> ":" <> pad seconds
     else pad minutes <> ":" <> pad seconds
  where
    pad n = if n < 10 then "0" <> show n else show n



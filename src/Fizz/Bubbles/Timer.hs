{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Timer
-- Description : Countdown timer component
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/timer/timer.go
--
-- A simple, flexible component for counting down.
-- The update frequency and output can be customized.

module Fizz.Bubbles.Timer
  ( -- * Types
    Timer
  , TimerMsg(..)

    -- * Construction
    -- | @GoRef bubbles/timer/timer.go:New
  , newTimer
    -- | @GoRef bubbles/timer/timer.go:NewWithInterval
  , newTimerWithInterval

    -- * Accessors
    -- | @GoRef bubbles/timer/timer.go:Model.Timeout
  , timeout
    -- | @GoRef bubbles/timer/timer.go:Model.Timedout
  , timedOut
    -- | @GoRef bubbles/timer/timer.go:Model.Running
  , running

    -- * Modification
    -- | @GoRef bubbles/timer/timer.go:Model.Toggle
  , toggle
    -- | @GoRef bubbles/timer/timer.go:Model.Start
  , start
    -- | @GoRef bubbles/timer/timer.go:Model.Stop
  , stop

    -- * Update
    -- | @GoRef bubbles/timer/timer.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/timer/timer.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Clock (NominalDiffTime)

-- | Timer state
--
-- @GoRef bubbles/timer/timer.go:Model
data Timer = Timer
  { timerDuration  :: !NominalDiffTime  -- ^ Initial duration
  , timerRemaining :: !NominalDiffTime  -- ^ Time remaining
  , timerInterval  :: !NominalDiffTime  -- ^ Tick interval
  , timerRunning   :: !Bool
  } deriving (Show, Eq)

-- | Timer messages
--
-- @GoRef bubbles/timer/timer.go:TickMsg
data TimerMsg
  = TimerTick !NominalDiffTime  -- ^ Time elapsed since last tick
  | StartTimer
  | StopTimer
  | ToggleTimer
  | ResetTimer
  deriving (Show, Eq)

-- | Create a new timer with default interval (1 second)
newTimer :: NominalDiffTime -> Timer
newTimer = newTimerWithInterval 1

-- | Create a new timer with custom interval
newTimerWithInterval :: NominalDiffTime -> NominalDiffTime -> Timer
newTimerWithInterval interval duration = Timer
  { timerDuration = duration
  , timerRemaining = duration
  , timerInterval = interval
  , timerRunning = False
  }

-- | Get the initial timeout duration
timeout :: Timer -> NominalDiffTime
timeout = timerDuration

-- | Check if timer has timed out
timedOut :: Timer -> Bool
timedOut t = timerRemaining t <= 0

-- | Check if timer is running
running :: Timer -> Bool
running = timerRunning

-- | Toggle timer running state
toggle :: Timer -> Timer
toggle t = t { timerRunning = not (timerRunning t) }

-- | Start the timer
start :: Timer -> Timer
start t = t { timerRunning = True }

-- | Stop the timer
stop :: Timer -> Timer
stop t = t { timerRunning = False }

-- | Update timer state
update :: TimerMsg -> Timer -> Timer
update msg t = case msg of
  TimerTick elapsed
    | timerRunning t -> 
        let remaining = timerRemaining t - elapsed
        in t { timerRemaining = max 0 remaining
             , timerRunning = remaining > 0
             }
    | otherwise -> t
  StartTimer -> start t
  StopTimer -> stop t
  ToggleTimer -> toggle t
  ResetTimer -> t { timerRemaining = timerDuration t, timerRunning = False }

-- | Render the timer as MM:SS or HH:MM:SS
view :: Timer -> ByteString
view t = BS8.pack $ formatDuration (timerRemaining t)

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



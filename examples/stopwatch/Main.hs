{-# LANGUAGE OverloadedStrings #-}

-- | Stopwatch Application
--
-- A multi-timer stopwatch demonstrating Hex features:
-- - Time tracking with formatted display
-- - Lap time recording
-- - Multiple stopwatches
--
-- Run with: stack run example-stopwatch

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime, NominalDiffTime)
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | A single stopwatch
data Stopwatch = Stopwatch
  { swName :: !String
  , swStartTime :: !(Maybe UTCTime)
  , swAccumulated :: !NominalDiffTime
  , swLaps :: ![NominalDiffTime]
  , swRunning :: !Bool
  } deriving (Show)

-- | Create a new stopwatch
newStopwatch :: String -> Stopwatch
newStopwatch name = Stopwatch
  { swName = name
  , swStartTime = Nothing
  , swAccumulated = 0
  , swLaps = []
  , swRunning = False
  }

-- | Application state
data Model = Model
  { stopwatches :: ![Stopwatch]
  , currentSw :: !Int
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { stopwatches =
      [ newStopwatch "Stopwatch 1"
      , newStopwatch "Stopwatch 2"
      , newStopwatch "Stopwatch 3"
      ]
  , currentSw = 0
  , shouldQuit = False
  }

-- | Get elapsed time for a stopwatch
getElapsed :: UTCTime -> Stopwatch -> NominalDiffTime
getElapsed now sw = case swStartTime sw of
  Nothing -> swAccumulated sw
  Just start -> swAccumulated sw + diffUTCTime now start

-- | Format time as HH:MM:SS.CC
formatTime :: NominalDiffTime -> String
formatTime t =
  let totalSeconds = realToFrac t :: Double
      hours = floor (totalSeconds / 3600) :: Int
      minutes = floor ((totalSeconds - fromIntegral hours * 3600) / 60) :: Int
      seconds = totalSeconds - fromIntegral hours * 3600 - fromIntegral minutes * 60
  in printf "%02d:%02d:%05.2f" hours minutes seconds

-- | Handle key events
handleKey :: UTCTime -> KeyEvent -> Model -> Model
handleKey now (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyUp       -> model { currentSw = max 0 (currentSw model - 1) }
  KeyDown     -> model { currentSw = min (length (stopwatches model) - 1) (currentSw model + 1) }
  KeyChar 'k' -> model { currentSw = max 0 (currentSw model - 1) }
  KeyChar 'j' -> model { currentSw = min (length (stopwatches model) - 1) (currentSw model + 1) }
  KeyChar ' ' -> toggleCurrent now model
  KeyEnter    -> toggleCurrent now model
  KeyChar 's' -> toggleCurrent now model
  KeyChar 'l' -> lapCurrent now model
  KeyChar 'r' -> resetCurrent model
  KeyChar 'c' -> clearLaps model
  KeyChar '1' -> model { currentSw = 0 }
  KeyChar '2' -> model { currentSw = min 1 (length (stopwatches model) - 1) }
  KeyChar '3' -> model { currentSw = min 2 (length (stopwatches model) - 1) }
  _           -> model

-- | Toggle current stopwatch
toggleCurrent :: UTCTime -> Model -> Model
toggleCurrent now model = model { stopwatches = updateAt (currentSw model) toggle (stopwatches model) }
  where
    toggle sw
      | swRunning sw = sw 
          { swRunning = False
          , swAccumulated = getElapsed now sw
          , swStartTime = Nothing
          }
      | otherwise = sw
          { swRunning = True
          , swStartTime = Just now
          }

-- | Record lap for current stopwatch
lapCurrent :: UTCTime -> Model -> Model
lapCurrent now model = model { stopwatches = updateAt (currentSw model) addLap (stopwatches model) }
  where
    addLap sw = sw { swLaps = take 5 (getElapsed now sw : swLaps sw) }

-- | Reset current stopwatch
resetCurrent :: Model -> Model
resetCurrent model = model { stopwatches = updateAt (currentSw model) reset (stopwatches model) }
  where
    reset sw = sw
      { swStartTime = Nothing
      , swAccumulated = 0
      , swLaps = []
      , swRunning = False
      }

-- | Clear laps for current stopwatch
clearLaps :: Model -> Model
clearLaps model = model { stopwatches = updateAt (currentSw model) (\sw -> sw { swLaps = [] }) (stopwatches model) }

-- | Update item at index
updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt n f xs = take n xs ++ [f (xs !! n)] ++ drop (n + 1) xs

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground red

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground red <> padding 1 2

selectedStyle :: Style
selectedStyle = bold <> foreground yellow

nameStyle :: Style
nameStyle = foreground white

timeStyle :: Style
timeStyle = bold <> foreground white

runningIcon :: Style
runningIcon = bold <> foreground green

stoppedIcon :: Style
stoppedIcon = faint

lapLabelStyle :: Style
lapLabelStyle = foreground cyan

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: UTCTime -> Model -> BS.ByteString
view now model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "STOPWATCH"
      , ""
      , stopwatchViews
      , ""
      , lapView
      , ""
      , render dimStyle "↑↓:Select  Space/s:Start/Stop  l:Lap  r:Reset  c:Clear  q:Quit"
      ]
    
    stopwatchViews = joinVertical posLeft $ zipWith (renderStopwatch now (currentSw model)) [0..] (stopwatches model)
    
    renderStopwatch :: UTCTime -> Int -> Int -> Stopwatch -> BS.ByteString
    renderStopwatch n cur idx sw = 
      let prefix = if cur == idx then render selectedStyle "▸ " else "  "
          icon = if swRunning sw then render runningIcon "⏵ " else render stoppedIcon "⏸ "
          name = render nameStyle (BS8.pack $ take 12 (swName sw ++ repeat ' '))
          time = render timeStyle (BS8.pack $ formatTime (getElapsed n sw))
      in prefix <> name <> "  " <> icon <> time
    
    currentLaps = swLaps (stopwatches model !! currentSw model)
    
    lapView = 
      if null currentLaps
      then render dimStyle "No laps recorded. Press 'l' to record a lap."
      else joinVertical posLeft $ zipWith renderLap [1..] (take 3 currentLaps)
    
    renderLap :: Int -> NominalDiffTime -> BS.ByteString
    renderLap idx t = render lapLabelStyle ("Lap " <> BS8.pack (show idx) <> ": ") <> 
                      BS8.pack (formatTime t)

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

runInteractive :: IO ()
runInteractive = do
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  runLoop initModel
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== STOPWATCH DEMO (Non-interactive) ==="
  putStrLn ""
  now <- getCurrentTime
  BS.hPut stdout (view now initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Get current time for display
  now <- getCurrentTime
  
  -- Render
  BS.hPut stdout (view now model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Check for input (non-blocking)
      hasInput <- hReady stdin
      model' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          let event = parseInput c
          case event of
            InputKey ke -> return (handleKey now ke model)
            _ -> return model
        else return model
      
      -- Small delay for smooth updates
      threadDelay 33000  -- ~30 FPS
      runLoop model'

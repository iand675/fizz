{-# LANGUAGE OverloadedStrings #-}

-- | Progress Bar Demo
--
-- Demonstrates the Hex.Bubbles.Progress component with
-- different styles and animated progress.
--
-- Run with: stack run example-progress

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Application state
data Model = Model
  { progress1 :: !Double  -- Download
  , progress2 :: !Double  -- Upload
  , progress3 :: !Double  -- Processing
  , paused :: !Bool
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { progress1 = 0.0
  , progress2 = 0.0
  , progress3 = 0.0
  , paused = False
  , shouldQuit = False
  }

-- | Advance progress values
tickProgress :: Model -> Model
tickProgress model
  | paused model = model
  | otherwise = model
      { progress1 = wrap (progress1 model + 0.012)
      , progress2 = wrap (progress2 model + 0.008)
      , progress3 = wrap (progress3 model + 0.015)
      }
  where
    wrap x = if x > 1.0 then 0.0 else x

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyChar ' ' -> model { paused = not (paused model) }
  KeyChar 'r' -> initModel
  _           -> model

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground green

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground green <> padding 1 2

labelStyle :: Style
labelStyle = bold <> foreground cyan

downloadBarStyle :: Style
downloadBarStyle = foreground blue

uploadBarStyle :: Style
uploadBarStyle = foreground yellow

processingBarStyle :: Style
processingBarStyle = foreground magenta

dimStyle :: Style
dimStyle = faint

runningStyle :: Style
runningStyle = bold <> foreground green

pausedStyle :: Style
pausedStyle = bold <> foreground red

-- | Render a progress bar
renderBar :: Style -> Double -> BS.ByteString
renderBar barStyle pct = 
  render barStyle (BS8.pack $ replicate filled '█') <>
  render dimStyle (BS8.pack $ replicate remaining '░') <>
  " " <> BS8.pack (printf "%5.1f%%" (pct * 100))
  where
    barWidth = 35
    filled = round (pct * fromIntegral barWidth) :: Int
    remaining = barWidth - filled

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    statusText = if paused model 
                 then render pausedStyle "PAUSED"
                 else render runningStyle "RUNNING"
    
    content = joinVertical posLeft
      [ render titleStyle "PROGRESS BAR DEMO"
      , ""
      , render labelStyle "Download:"
      , renderBar downloadBarStyle (progress1 model)
      , ""
      , render labelStyle "Upload:"
      , renderBar uploadBarStyle (progress2 model)
      , ""
      , render labelStyle "Processing:"
      , renderBar processingBarStyle (progress3 model)
      , ""
      , "Status: " <> statusText
      , render dimStyle "Space: Pause/Resume  r: Reset  q: Quit"
      ]

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY
    then runInteractive
    else runNonInteractive

-- | Run in interactive mode (with TTY)
runInteractive :: IO ()
runInteractive = do
  -- Set up terminal
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  
  -- Enter alternate screen and hide cursor
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  
  -- Run the main loop
  runLoop initModel
  
  -- Cleanup
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  
  putStrLn "Goodbye!"

-- | Run in non-interactive mode (no TTY) - show a few frames then exit
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== PROGRESS BAR DEMO (Non-interactive) ==="
  putStrLn ""
  -- Show a few progress states
  mapM_ showFrame [0.0, 0.25, 0.5, 0.75, 1.0]
  putStrLn "(Non-interactive mode - exiting)"
  where
    showFrame p = do
      let bar = BS.concat
            [ BS8.pack $ replicate filled '█'
            , BS8.pack $ replicate remaining '░'
            , " "
            , BS8.pack $ printf "%5.1f%%" (p * 100 :: Double)
            ]
          barWidth = 35 :: Int
          filled = round (p * fromIntegral barWidth) :: Int
          remaining = barWidth - filled
      BS8.putStrLn $ BS.concat ["  Progress: ", bar]
      threadDelay 100000

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (view model)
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
            InputKey ke -> return (handleKey ke model)
            _ -> return model
        else return model
      
      -- Tick progress
      threadDelay 50000  -- 50ms
      runLoop (tickProgress model')

{-# LANGUAGE OverloadedStrings #-}

-- | Spinner Demo
--
-- Demonstrates the Hex.Bubbles.Spinner component with multiple
-- spinner styles animating simultaneously.
--
-- Run with: stack run example-spinner

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import qualified Fizz.Bubbles.Spinner as S
import Fizz.Style

-- | All spinner styles to demonstrate
spinnerStyles :: [(String, S.SpinnerStyle)]
spinnerStyles =
  [ ("Line       ", S.line)
  , ("Dots       ", S.dots)
  , ("MiniDot    ", S.miniDot)
  , ("Jump       ", S.jump)
  , ("Pulse      ", S.pulse)
  , ("Points     ", S.points)
  , ("Globe      ", S.globe)
  , ("Moon       ", S.moon)
  , ("Monkey     ", S.monkey)
  , ("Meter      ", S.meter)
  , ("Hamburger  ", S.hamburger)
  ]

-- | State for all spinners
data Model = Model
  { spinners :: ![S.Spinner]
  , startTime :: !UTCTime
  , shouldQuit :: !Bool
  }

-- | Initialize model with all spinner styles
initModel :: UTCTime -> Model
initModel t = Model
  { spinners = map (S.newSpinner . snd) spinnerStyles
  , startTime = t
  , shouldQuit = False
  }

-- | Tick all spinners
tickSpinners :: Model -> Model
tickSpinners model = model { spinners = map (S.update S.Tick) (spinners model) }

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground cyan

headerStyle :: Style
headerStyle = bold <> foreground cyan

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

spinnerLabelStyle :: Style
spinnerLabelStyle = foreground white

spinnerValueStyle :: Style
spinnerValueStyle = foreground yellow

dimStyle :: Style
dimStyle = faint

-- | Render the view
viewModel :: Model -> UTCTime -> BS.ByteString
viewModel model now = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , stripTrailingNewlines $ render boxStyle content
  ]
  where
    elapsed = BS8.pack $ show (round (diffUTCTime now (startTime model)) :: Int) ++ "s"
    
    content = joinVertical posLeft
      [ render titleStyle "SPINNER STYLES DEMO"
      , ""
      , spinnerRows
      , ""
      , "Running for: " <> elapsed
      , render dimStyle "Press 'q' to quit"
      ]
    
    spinnerRows = joinVertical posLeft $ zipWith renderSpinnerRow spinnerStyles (spinners model)
    
    renderSpinnerRow :: (String, S.SpinnerStyle) -> S.Spinner -> BS.ByteString
    renderSpinnerRow (name, _) spinner = 
      render spinnerLabelStyle (BS8.pack name) <> " " <> render spinnerValueStyle (S.view spinner)

-- | Strip trailing newlines to prevent scrollback
stripTrailingNewlines :: BS.ByteString -> BS.ByteString
stripTrailingNewlines bs
  | BS.null bs = bs
  | BS.last bs == 0x0A = stripTrailingNewlines (BS.init bs)
  | otherwise = bs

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
  
  -- Initialize
  now <- getCurrentTime
  let model = initModel now
  
  -- Run the main loop
  runLoop model
  
  -- Cleanup
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  
  putStrLn "Goodbye!"

-- | Run in non-interactive mode (no TTY) - show spinner frames
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== SPINNER DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "Available spinner styles:"
  mapM_ showSpinnerFrames spinnerStyles
  putStrLn ""
  putStrLn "(Non-interactive mode - exiting)"
  where
    showSpinnerFrames (name, style) = do
      let spinner = S.newSpinner style
          frames = take 8 $ iterate (S.update S.Tick) spinner
      putStr $ "  " ++ name ++ ": "
      mapM_ (\s -> do
        BS.hPut stdout (S.view s)
        putStr " "
        ) frames
      putStrLn ""

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  now <- getCurrentTime
  BS.hPut stdout (viewModel model now)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Check for input
      hasInput <- hReady stdin
      model' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey (KeyEvent (KeyChar 'q') _) -> return model { shouldQuit = True }
            InputKey (KeyEvent KeyEscape _) -> return model { shouldQuit = True }
            _ -> return model
        else return model
      
      -- Tick spinners at ~80ms intervals (matching spinner FPS)
      threadDelay 80000
      runLoop (tickSpinners model')

{-# LANGUAGE OverloadedStrings #-}

-- | Tea Counter Demo
--
-- Demonstrates the basic Elm Architecture (Model-Update-View) pattern
-- using the Hex.Tea module.
--
-- Controls:
-- - Up arrow / k: Increment counter
-- - Down arrow / j: Decrement counter  
-- - r: Reset to zero
-- - q: Quit
--
-- Run with: stack run example-tea

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..), noMod)
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Application state
data Model = Model
  { counter :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages that can update the model
data Msg
  = Increment
  | Decrement
  | Reset
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { counter = 0
  , shouldQuit = False
  }

-- | Update the model based on a message
update :: Msg -> Model -> Model
update msg model = case msg of
  Increment -> model { counter = counter model + 1 }
  Decrement -> model { counter = counter model - 1 }
  Reset     -> model { counter = 0 }
  Quit      -> model { shouldQuit = True }
  NoOp      -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp      -> Increment
  KeyDown    -> Decrement
  KeyChar 'k' -> Increment
  KeyChar 'j' -> Decrement
  KeyChar 'r' -> Reset
  KeyChar 'q' -> Quit
  KeyEscape     -> Quit
  _          -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold

boxStyle :: Style
boxStyle = border roundedBorder <> padding 1 2

counterStyle :: Style
counterStyle = bold <> foreground cyan

labelStyle :: Style
labelStyle = faint

-- | Render the model to a ByteString
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "TEA COUNTER DEMO"
      , ""
      , "Counter: " <> render counterStyle (BS8.pack $ padLeft 6 ' ' (show (counter model)))
      , ""
      , render labelStyle "↑/k  Increment"
      , render labelStyle "↓/j  Decrement"
      , render labelStyle " r   Reset"
      , render labelStyle " q   Quit"
      ]
    
    padLeft :: Int -> Char -> String -> String
    padLeft n c s = replicate (n - length s) c ++ s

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

-- | Run in non-interactive mode (no TTY) - demonstrate the update cycle
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== TEA COUNTER DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "Demonstrating the Elm Architecture update cycle:"
  putStrLn ""
  
  let model0 = initModel
  putStrLn $ "Initial: counter = " ++ show (counter model0)
  
  let model1 = update Increment model0
  putStrLn $ "After Increment: counter = " ++ show (counter model1)
  
  let model2 = update Increment model1
  putStrLn $ "After Increment: counter = " ++ show (counter model2)
  
  let model3 = update Decrement model2
  putStrLn $ "After Decrement: counter = " ++ show (counter model3)
  
  let model4 = update Reset model3
  putStrLn $ "After Reset: counter = " ++ show (counter model4)
  
  putStrLn ""
  putStrLn "Static view output:"
  BS.hPut stdout (view model2)
  hFlush stdout
  
  putStrLn "(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (view model)
  hFlush stdout
  
  -- Check for quit
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      hasInput <- hReady stdin
      if hasInput
        then do
          c <- BS.hGetSome stdin 32
          let event = parseInput c
          case event of
            InputKey ke -> do
              let msg = handleKey ke
                  model' = update msg model
              runLoop model'
            _ -> runLoop model
        else do
          threadDelay 16000  -- ~60 FPS
          runLoop model

{-# LANGUAGE OverloadedStrings #-}

-- | Alternate Screen Toggle Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/altscreen-toggle
--
-- Demonstrates toggling between the main screen buffer and the
-- alternate screen buffer.
--
-- Controls:
-- - Space: Toggle between main and alternate screen
-- - q/Esc: Quit
--
-- Run with: stack run example-altscreen

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Application state
data Model = Model
  { altScreen :: !Bool    -- Are we on the alternate screen?
  , toggleCount :: !Int   -- How many times have we toggled?
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = Toggle
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model (start on alternate screen for typical TUI behavior)
initModel :: Model
initModel = Model
  { altScreen = True
  , toggleCount = 0
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> (Model, Maybe BS.ByteString)
update msg model = case msg of
  Toggle -> 
    let newAlt = not (altScreen model)
        cmd = if newAlt then Just Seq.enableAltScreen else Just Seq.disableAltScreen
    in (model { altScreen = newAlt, toggleCount = toggleCount model + 1 }, cmd)
  Quit -> (model { shouldQuit = True }, Nothing)
  NoOp -> (model, Nothing)

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyChar ' ' -> Toggle
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
altScreenStyle :: Style
altScreenStyle = border roundedBorder <> borderForeground blue <> padding 1 2

mainScreenStyle :: Style
mainScreenStyle = border roundedBorder <> borderForeground green <> padding 1 2

altTitleStyle :: Style
altTitleStyle = bold <> foreground blue

mainTitleStyle :: Style
mainTitleStyle = bold <> foreground green

labelStyle :: Style
labelStyle = foreground white

valueStyle :: Style
valueStyle = bold

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    boxStyle = if altScreen model then altScreenStyle else mainScreenStyle
    titleStyle = if altScreen model then altTitleStyle else mainTitleStyle
    screenLabel = if altScreen model then "ALTERNATE" else "MAIN"
    
    content = joinVertical posLeft
      [ render titleStyle $ screenLabel <> " SCREEN BUFFER"
      , ""
      , render labelStyle "Current screen: " <> render valueStyle screenLabel
      , render labelStyle "Toggle count: " <> render valueStyle (BS8.pack $ show (toggleCount model))
      , ""
      , if altScreen model
        then joinVertical posLeft
          [ "The alternate screen is a separate buffer."
          , "Your terminal history is preserved."
          ]
        else joinVertical posLeft
          [ "The main screen shows your normal terminal."
          , "Output here affects scrollback."
          ]
      , ""
      , render dimStyle "Space: Toggle screen • q: Quit"
      ]

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

-- | Run in interactive mode
runInteractive :: IO ()
runInteractive = do
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  
  -- Start on alternate screen
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  
  finalModel <- runLoop initModel
  
  -- Cleanup - ensure we return to main screen
  when (altScreen finalModel) $ do
    BS.hPut stdout Seq.disableAltScreen
  BS.hPut stdout Seq.showCursor
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"
  where
    when :: Bool -> IO () -> IO ()
    when True action = action
    when False _ = return ()

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== ALTSCREEN DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "This demo shows toggling between screen buffers."
  putStrLn ""
  putStrLn "Alternate screen view:"
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn ""
  putStrLn "Main screen view:"
  BS.hPut stdout (view initModel { altScreen = False })
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO Model
runLoop model = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return model
    else do
      hasInput <- hReady stdin
      if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> do
              let (model', cmd) = update (handleKey ke) model
              -- Execute screen switch command if any
              case cmd of
                Just c' -> BS.hPut stdout c' >> hFlush stdout
                Nothing -> return ()
              runLoop model'
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model

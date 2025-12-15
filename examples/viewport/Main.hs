{-# LANGUAGE OverloadedStrings #-}

-- | Viewport Demo
--
-- Demonstrates a scrollable content area with keyboard navigation.
--
-- Run with: stack run example-viewport

module Main (main) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Sample content
sampleContent :: V.Vector T.Text
sampleContent = V.fromList
  [ "Welcome to Hex!"
  , ""
  , "Hex is a Haskell port of the Charmbracelet terminal UI"
  , "ecosystem. It provides a rich set of components for building"
  , "beautiful terminal applications."
  , ""
  , "FEATURES"
  , "--------"
  , "• Elm Architecture (Model-Update-View)"
  , "• Rich styling with colors and borders"
  , "• Reusable components (spinners, inputs, lists, etc.)"
  , "• Spring physics animations"
  , "• Markdown rendering"
  , "• Interactive forms"
  , "• Concurrent output regions"
  , ""
  , "GETTING STARTED"
  , "---------------"
  , "1. Add 'hex' to your dependencies"
  , "2. Import Hex.Tea for the runtime"
  , "3. Define your Model, Msg, update, and view"
  , "4. Run with runProgram"
  , ""
  , "Here's a simple example:"
  , ""
  , "  data Model = Model { counter :: Int }"
  , ""
  , "  data Msg = Increment | Decrement"
  , ""
  , "  update :: Msg -> Model -> (Model, Cmd Msg)"
  , "  update Increment m = (m { counter = counter m + 1 }, none)"
  , "  update Decrement m = (m { counter = counter m - 1 }, none)"
  , ""
  , "  view :: Model -> ByteString"
  , "  view m = \"Counter: \" <> BS8.pack (show (counter m))"
  , ""
  , "-------------------"
  , "END OF CONTENT"
  , "-------------------"
  ]

-- | Application state
data Model = Model
  { scrollOffset :: !Int
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { scrollOffset = 0
  , shouldQuit = False
  }

-- | Constants
viewportHeight :: Int
viewportHeight = 15

totalLines :: Int
totalLines = V.length sampleContent

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyUp       -> model { scrollOffset = max 0 (scrollOffset model - 1) }
  KeyDown     -> model { scrollOffset = min (totalLines - viewportHeight) (scrollOffset model + 1) }
  KeyChar 'k' -> model { scrollOffset = max 0 (scrollOffset model - 1) }
  KeyChar 'j' -> model { scrollOffset = min (totalLines - viewportHeight) (scrollOffset model + 1) }
  KeyPageUp   -> model { scrollOffset = max 0 (scrollOffset model - 10) }
  KeyPageDown -> model { scrollOffset = min (totalLines - viewportHeight) (scrollOffset model + 10) }
  KeyHome     -> model { scrollOffset = 0 }
  KeyEnd      -> model { scrollOffset = totalLines - viewportHeight }
  _           -> model

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

lineInfoStyle :: Style
lineInfoStyle = foreground cyan

scrollBarStyle :: Style
scrollBarStyle = faint

dimStyle :: Style
dimStyle = faint

-- | Render the view
viewModel :: Model -> BS.ByteString
viewModel model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    visibleLines = V.slice (scrollOffset model) viewportHeight sampleContent
    
    content = joinVertical posLeft
      [ render titleStyle "VIEWPORT DEMO"
      , ""
      , viewportContent
      , ""
      , statusLine
      , render dimStyle "↑↓/jk: Scroll  PgUp/PgDn: Page  Home/End: Jump  q: Quit"
      ]
    
    viewportContent = joinVertical posLeft $ V.toList $ V.map TE.encodeUtf8 visibleLines
    
    lineInfo = BS8.pack $ show (scrollOffset model + 1) ++ "/" ++ show totalLines
    
    scrollBar = 
      let pct = if totalLines <= viewportHeight
                then 1.0
                else fromIntegral (scrollOffset model) / 
                     fromIntegral (totalLines - viewportHeight)
          barWidth = 20
          pos = round (pct * fromIntegral (barWidth - 1)) :: Int
          bar = replicate pos '░' ++ "█" ++ replicate (barWidth - pos - 1) '░'
      in BS8.pack $ "[" ++ bar ++ "]"
    
    statusLine = "Line " <> render lineInfoStyle lineInfo <> " " <> render scrollBarStyle scrollBar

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
  putStrLn "=== VIEWPORT DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (viewModel initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (viewModel model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      c <- BS.hGetSome stdin 32
      case parseInput c of
        InputKey ke -> runLoop (handleKey ke model)
        _ -> runLoop model

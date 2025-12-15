{-# LANGUAGE OverloadedStrings #-}

-- | Markdown Demo
--
-- Demonstrates the Hex.Markdown module for rendering
-- markdown content in the terminal.
--
-- Run with: stack run example-markdown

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
import qualified Fizz.Markdown as M
import Fizz.Style

-- | Sample markdown content
sampleMarkdown :: T.Text
sampleMarkdown = T.unlines
  [ "# Welcome to Hex"
  , ""
  , "**Hex** is a _Haskell_ port of the Charmbracelet terminal UI ecosystem."
  , ""
  , "## Features"
  , ""
  , "- Elm Architecture (Model-Update-View)"
  , "- Rich styling with colors and borders"
  , "- Reusable components"
  , "  - Spinners"
  , "  - Text inputs"
  , "  - Lists and tables"
  , "  - Progress bars"
  , "- Spring physics animations"
  , "- Markdown rendering"
  , ""
  , "## Code Example"
  , ""
  , "```haskell"
  , "data Model = Model { counter :: Int }"
  , ""
  , "update :: Msg -> Model -> Model"
  , "update Increment m = m { counter = counter m + 1 }"
  , "update Decrement m = m { counter = counter m - 1 }"
  , "```"
  , ""
  , "## Links"
  , ""
  , "Check out [Charmbracelet](https://charm.sh) for the original Go libraries."
  , ""
  , "---"
  , ""
  , "> \"The best terminal UIs are built with Hex!\""
  , "> — Anonymous Developer"
  , ""
  , "## Installation"
  , ""
  , "1. Add `hex` to your dependencies"
  , "2. Import the modules you need"
  , "3. Build your TUI application"
  , ""
  , "That's it! Happy coding!"
  ]

-- | Application state
data Model = Model
  { renderedContent :: !(V.Vector T.Text)
  , scrollOffset :: !Int
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { renderedContent = V.fromList $ T.lines $ TE.decodeUtf8 rendered
  , scrollOffset = 0
  , shouldQuit = False
  }
  where
    rendered = M.render sampleMarkdown

viewportHeight :: Int
viewportHeight = 20

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyUp       -> model { scrollOffset = max 0 (scrollOffset model - 1) }
  KeyDown     -> model { scrollOffset = min maxScroll (scrollOffset model + 1) }
  KeyChar 'k' -> model { scrollOffset = max 0 (scrollOffset model - 1) }
  KeyChar 'j' -> model { scrollOffset = min maxScroll (scrollOffset model + 1) }
  KeyPageUp   -> model { scrollOffset = max 0 (scrollOffset model - 10) }
  KeyPageDown -> model { scrollOffset = min maxScroll (scrollOffset model + 10) }
  KeyHome     -> model { scrollOffset = 0 }
  KeyEnd      -> model { scrollOffset = maxScroll }
  _           -> model
  where
    maxScroll = max 0 (V.length (renderedContent model) - viewportHeight)

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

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
    totalLines = V.length (renderedContent model)
    visibleLines = V.slice (scrollOffset model) (min viewportHeight (totalLines - scrollOffset model)) (renderedContent model)
    
    content = joinVertical posLeft
      [ render titleStyle "MARKDOWN DEMO"
      , ""
      , viewportContent
      , ""
      , render dimStyle "↑↓/jk: Scroll  PgUp/PgDn: Page  Home/End: Jump  q: Quit"
      ]
    
    viewportContent = joinVertical posLeft $ V.toList $ V.map TE.encodeUtf8 visibleLines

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

-- | Run in non-interactive mode (no TTY)
runNonInteractive :: IO ()
runNonInteractive = do
  -- Just print the rendered markdown and exit
  putStrLn "=== MARKDOWN DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout $ M.render sampleMarkdown
  putStrLn ""
  putStrLn "(Non-interactive mode - exiting)"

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

{-# LANGUAGE OverloadedStrings #-}

-- | Table Demo
--
-- Demonstrates a data table with column headers and row selection.
--
-- Run with: stack run example-table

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

-- | Sample data: popular repos
data Repo = Repo
  { repoName :: !T.Text
  , repoStars :: !Int
  , repoLang :: !T.Text
  , repoLicense :: !T.Text
  } deriving (Show, Eq)

-- | Sample repositories
repos :: V.Vector Repo
repos = V.fromList
  [ Repo "linux"        180000 "C"          "GPL-2.0"
  , Repo "react"        220000 "JavaScript" "MIT"
  , Repo "tensorflow"   180000 "Python"     "Apache-2.0"
  , Repo "vscode"       160000 "TypeScript" "MIT"
  , Repo "flutter"      160000 "Dart"       "BSD-3"
  , Repo "kubernetes"   105000 "Go"         "Apache-2.0"
  , Repo "rust"          90000 "Rust"       "MIT/Apache"
  , Repo "typescript"    98000 "TypeScript" "Apache-2.0"
  , Repo "node"         102000 "JavaScript" "MIT"
  , Repo "deno"          93000 "TypeScript" "MIT"
  ]

-- | Application state
data Model = Model
  { cursor :: !Int
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { cursor = 0
  , shouldQuit = False
  }

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyUp       -> model { cursor = max 0 (cursor model - 1) }
  KeyDown     -> model { cursor = min (V.length repos - 1) (cursor model + 1) }
  KeyChar 'k' -> model { cursor = max 0 (cursor model - 1) }
  KeyChar 'j' -> model { cursor = min (V.length repos - 1) (cursor model + 1) }
  KeyHome     -> model { cursor = 0 }
  KeyEnd      -> model { cursor = V.length repos - 1 }
  _           -> model

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground yellow

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground yellow <> padding 1 2

headerStyle :: Style
headerStyle = bold <> foreground cyan

selectedRowStyle :: Style
selectedRowStyle = bold <> background yellow <> foreground black

normalRowStyle :: Style
normalRowStyle = emptyStyle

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
    content = joinVertical posLeft
      [ render titleStyle "POPULAR REPOSITORIES"
      , ""
      , headerRow
      , tableRows
      , ""
      , render dimStyle "↑/k: Up  ↓/j: Down  Home/End: Jump  q: Quit"
      ]
    
    headerRow = render headerStyle $ 
      "Repository     " <> "Stars     " <> "Language    " <> "License"
    
    tableRows = joinVertical posLeft $ V.toList $ V.imap renderRow repos
    
    renderRow :: Int -> Repo -> BS.ByteString
    renderRow idx repo =
      let style = if cursor model == idx then selectedRowStyle else normalRowStyle
          row = TE.encodeUtf8 (T.justifyLeft 15 ' ' (repoName repo)) <>
                formatStars (repoStars repo) <>
                TE.encodeUtf8 (T.justifyLeft 12 ' ' (repoLang repo)) <>
                TE.encodeUtf8 (T.justifyLeft 12 ' ' (repoLicense repo))
      in render style row
    
    formatStars :: Int -> BS.ByteString
    formatStars n
      | n >= 1000 = BS8.pack $ padLeft 7 ' ' (show (n `div` 1000) ++ "k") ++ "   "
      | otherwise = BS8.pack $ padLeft 10 ' ' (show n)
    
    padLeft :: Int -> Char -> String -> String
    padLeft n c s = replicate (n - length s) c ++ s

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
  putStrLn "=== TABLE DEMO (Non-interactive) ==="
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

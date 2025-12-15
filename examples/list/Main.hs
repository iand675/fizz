{-# LANGUAGE OverloadedStrings #-}

-- | List Demo
--
-- Demonstrates a simple navigable list with selection.
--
-- Run with: stack run example-list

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

-- Note: This is a simplified list example that doesn't use the full Hex.Bubbles.List
-- component, to demonstrate basic list navigation patterns.

-- | A programming language item
data Language = Language
  { langName :: !T.Text
  , langYear :: !Int
  , langParadigm :: !T.Text
  } deriving (Show, Eq)

-- | Sample data
languages :: V.Vector Language
languages = V.fromList
  [ Language "Haskell"    1990 "Functional"
  , Language "Rust"       2010 "Systems"
  , Language "Python"     1991 "Multi-paradigm"
  , Language "Go"         2009 "Concurrent"
  , Language "TypeScript" 2012 "Object-oriented"
  , Language "Scala"      2004 "Functional/OOP"
  , Language "Elixir"     2011 "Functional"
  , Language "Kotlin"     2011 "Multi-paradigm"
  , Language "Swift"      2014 "Multi-paradigm"
  , Language "Clojure"    2007 "Functional"
  , Language "F#"         2005 "Functional"
  , Language "OCaml"      1996 "Functional"
  ]

-- | Application state
data Model = Model
  { cursor       :: !Int
  , selectedLang :: !(Maybe Language)
  , shouldQuit   :: !Bool
  }

-- | Initialize model
initModel :: Model
initModel = Model
  { cursor = 0
  , selectedLang = Nothing
  , shouldQuit = False
  }

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape   -> model { shouldQuit = True }
  KeyUp       -> model { cursor = max 0 (cursor model - 1) }
  KeyDown     -> model { cursor = min (V.length languages - 1) (cursor model + 1) }
  KeyChar 'k' -> model { cursor = max 0 (cursor model - 1) }
  KeyChar 'j' -> model { cursor = min (V.length languages - 1) (cursor model + 1) }
  KeyHome     -> model { cursor = 0 }
  KeyEnd      -> model { cursor = V.length languages - 1 }
  KeyEnter    -> model { selectedLang = Just (languages V.! cursor model) }
  _           -> model

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

selectedMarkerStyle :: Style
selectedMarkerStyle = bold <> foreground yellow

selectedItemStyle :: Style
selectedItemStyle = bold <> foreground white

normalItemStyle :: Style
normalItemStyle = emptyStyle

detailLabelStyle :: Style
detailLabelStyle = bold <> foreground green

detailValueStyle :: Style
detailValueStyle = bold <> foreground white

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
    -- Show 8 items at a time
    height = 8
    startIdx = max 0 (cursor model - height `div` 2)
    endIdx = min (V.length languages) (startIdx + height)
    visibleLangs = V.slice startIdx (endIdx - startIdx) languages
    
    content = joinVertical posLeft
      [ render titleStyle "PROGRAMMING LANGUAGES"
      , ""
      , listView
      , ""
      , detailView
      , ""
      , render dimStyle "↑/k: Up  ↓/j: Down  Enter: Select  q: Quit"
      ]
    
    listView = joinVertical posLeft $ V.toList $ V.imap (\i lang -> 
      renderItem (i + startIdx == cursor model) lang) visibleLangs
    
    renderItem :: Bool -> Language -> BS.ByteString
    renderItem isSelected lang =
      let marker = if isSelected then render selectedMarkerStyle "▸ " else "  "
          style = if isSelected then selectedItemStyle else normalItemStyle
          name = TE.encodeUtf8 $ T.justifyLeft 15 ' ' (langName lang)
          year = BS8.pack $ show (langYear lang)
          paradigm = TE.encodeUtf8 $ T.justifyLeft 15 ' ' (langParadigm lang)
      in marker <> render style (name <> " " <> year <> "  " <> paradigm)
    
    detailView = case selectedLang model of
      Nothing -> render dimStyle "Press Enter to select a language"
      Just lang -> joinVertical posLeft
        [ render detailLabelStyle "Selected: " <> render detailValueStyle (TE.encodeUtf8 (langName lang))
        , "Year: " <> BS8.pack (show (langYear lang)) <> "  Paradigm: " <> TE.encodeUtf8 (langParadigm lang)
        ]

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
  putStrLn "=== LIST DEMO (Non-interactive) ==="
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

{-# LANGUAGE OverloadedStrings #-}

-- | Split Editors Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/split-editors
--
-- Demonstrates a split-pane interface with focus management.
-- Two text areas side by side, with Tab to switch focus.
--
-- Controls:
-- - Tab: Switch focus between panes
-- - Type: Add text to focused pane
-- - Backspace: Delete character
-- - q (when empty): Quit
--
-- Run with: stack run example-split-editors

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Which pane has focus
data Focus = LeftPane | RightPane
  deriving (Eq, Show)

-- | Application state
data Model = Model
  { leftText :: !T.Text
  , rightText :: !T.Text
  , focus :: !Focus
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = SwitchFocus
  | TypeChar Char
  | DeleteChar
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { leftText = ""
  , rightText = ""
  , focus = LeftPane
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  SwitchFocus -> model { focus = if focus model == LeftPane then RightPane else LeftPane }
  TypeChar c -> case focus model of
    LeftPane -> model { leftText = T.snoc (leftText model) c }
    RightPane -> model { rightText = T.snoc (rightText model) c }
  DeleteChar -> case focus model of
    LeftPane -> model { leftText = if T.null (leftText model) then "" else T.init (leftText model) }
    RightPane -> model { rightText = if T.null (rightText model) then "" else T.init (rightText model) }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: Model -> KeyEvent -> Msg
handleKey model (KeyEvent key _mods) = case key of
  KeyTab       -> SwitchFocus
  KeyBackspace -> DeleteChar
  KeyChar 'q'
    | T.null (leftText model) && T.null (rightText model) -> Quit
    | otherwise -> TypeChar 'q'
  KeyChar c
    | c >= ' ' && c <= '~' -> TypeChar c
    | otherwise -> NoOp
  KeyEscape -> Quit
  _ -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground cyan

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

leftPaneBorder :: Style
leftPaneBorder = border normalBorder <> borderForeground blue

rightPaneBorder :: Style
rightPaneBorder = border normalBorder <> borderForeground magenta

focusedTitle :: Style
focusedTitle = bold <> foreground yellow

normalTitle :: Style
normalTitle = faint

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
    content = joinVertical posLeft
      [ render titleStyle "SPLIT EDITORS"
      , ""
      , panes
      , ""
      , render dimStyle "Tab: Switch pane • Type to edit • Backspace: Delete • Esc: Quit"
      ]
    
    panes = joinHorizontal posTop [leftPane, "  ", rightPane]
    
    leftTitle = if focus model == LeftPane 
                then render focusedTitle "LEFT (focused)"
                else render normalTitle "LEFT"
    
    rightTitle = if focus model == RightPane 
                 then render focusedTitle "RIGHT (focused)"
                 else render normalTitle "RIGHT"
    
    leftPane = render leftPaneBorder $ joinVertical posLeft $
      [ leftTitle, "" ] ++
      renderContent (leftText model) (focus model == LeftPane) ++
      [ "" ]
    
    rightPane = render rightPaneBorder $ joinVertical posLeft $
      [ rightTitle, "" ] ++
      renderContent (rightText model) (focus model == RightPane) ++
      [ "" ]
    
    renderContent :: T.Text -> Bool -> [BS.ByteString]
    renderContent txt hasFocus =
      let lns = wrapText 22 txt
          contentLines = map (\line -> BS8.pack $ T.unpack $ T.justifyLeft 22 ' ' line) $ take 6 lns
          cursorLine = if hasFocus && length lns <= 6
                       then [BS8.pack $ replicate 21 ' ' ++ "▋"]
                       else []
          emptyLines = replicate (6 - length lns - length cursorLine) (BS8.replicate 22 ' ')
      in contentLines ++ cursorLine ++ emptyLines

-- | Simple text wrapping
wrapText :: Int -> T.Text -> [T.Text]
wrapText width txt
  | T.null txt = []
  | otherwise = 
      let (line, rest) = T.splitAt width txt
      in line : wrapText width rest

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
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  runLoop initModel
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== SPLIT EDITORS DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else do
      hasInput <- hReady stdin
      if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> runLoop (update (handleKey model ke) model)
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model

{-# LANGUAGE OverloadedStrings #-}

-- | Result Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/result
--
-- Demonstrates returning a value from a TUI application.
-- User selects an option and the selection is printed after exit.
--
-- Controls:
-- - j/k or Up/Down: Navigate
-- - Enter: Select and quit
-- - q/Esc: Quit without selecting
--
-- Run with: stack run example-result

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

-- | Choice options
data Choice = Choice
  { choiceId :: !String
  , choiceName :: !String
  , choiceDesc :: !String
  } deriving (Show, Eq)

choices :: [Choice]
choices =
  [ Choice "vim" "Vim" "Modal text editor"
  , Choice "emacs" "Emacs" "Extensible text editor"
  , Choice "vscode" "VS Code" "Visual Studio Code"
  , Choice "sublime" "Sublime" "Sublime Text"
  , Choice "nano" "Nano" "Simple terminal editor"
  ]

-- | Application state
data Model = Model
  { selected :: !Int
  , confirmed :: !(Maybe Choice)
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = MoveUp
  | MoveDown
  | Confirm
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { selected = 0
  , confirmed = Nothing
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  MoveUp -> model { selected = max 0 (selected model - 1) }
  MoveDown -> model { selected = min (length choices - 1) (selected model + 1) }
  Confirm -> model { confirmed = Just (choices !! selected model), shouldQuit = True }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp       -> MoveUp
  KeyDown     -> MoveDown
  KeyChar 'k' -> MoveUp
  KeyChar 'j' -> MoveDown
  KeyEnter    -> Confirm
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground magenta

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground magenta <> padding 1 2

selectedStyle :: Style
selectedStyle = bold <> foreground yellow

nameStyle :: Style
nameStyle = bold

descStyle :: Style
descStyle = faint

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
      [ render titleStyle "SELECT YOUR EDITOR"
      , ""
      , choiceList
      , ""
      , render dimStyle "↑/k ↓/j: Navigate • Enter: Select • q: Cancel"
      ]
    
    choiceList = joinVertical posLeft $ zipWith renderChoice [0..] choices
    
    renderChoice :: Int -> Choice -> BS.ByteString
    renderChoice idx choice =
      let marker = if idx == selected model 
                   then render selectedStyle "▶ " 
                   else "  "
          name = render nameStyle (BS8.pack $ take 12 (choiceName choice ++ replicate 12 ' '))
          desc = render descStyle (BS8.pack $ choiceDesc choice)
      in marker <> name <> "  " <> desc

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
  
  finalModel <- runLoop initModel
  
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  
  -- Print the result
  case confirmed finalModel of
    Just choice -> do
      putStrLn ""
      putStrLn $ "You selected: " ++ choiceName choice
      putStrLn $ "  ID: " ++ choiceId choice
      putStrLn $ "  Description: " ++ choiceDesc choice
      putStrLn ""
    Nothing -> do
      putStrLn ""
      putStrLn "No selection made."
      putStrLn ""

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== RESULT DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\nResult of selection (if Enter was pressed):"
  putStrLn "  You selected: Vim"
  putStrLn "  ID: vim"
  putStrLn "  Description: Modal text editor"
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
            InputKey ke -> runLoop (update (handleKey ke) model)
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model

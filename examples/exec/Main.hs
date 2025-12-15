{-# LANGUAGE OverloadedStrings #-}

-- | Exec Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/exec
--
-- Demonstrates running external commands from within a TUI.
-- Temporarily suspends the TUI to run the command.
--
-- Controls:
-- - Enter: Run selected command
-- - j/k or Up/Down: Navigate
-- - q/Esc: Quit
--
-- Run with: stack run example-exec

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..), TerminalAttributes)
import System.Posix.IO (stdInput)
import System.Process (callCommand)
import Control.Exception (try, SomeException)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Available commands
data Command = Command
  { cmdName :: !String
  , cmdDesc :: !String
  , cmdExec :: !String
  } deriving (Show)

commands :: [Command]
commands =
  [ Command "ls" "List current directory" "ls -la"
  , Command "date" "Show current date/time" "date"
  , Command "whoami" "Show current user" "whoami"
  , Command "pwd" "Print working directory" "pwd"
  , Command "uname" "System information" "uname -a"
  ]

-- | Application state
data Model = Model
  { selected :: !Int
  , lastOutput :: !(Maybe String)
  , lastError :: !(Maybe String)
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = MoveUp
  | MoveDown
  | Execute
  | SetOutput String
  | SetError String
  | ClearOutput
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { selected = 0
  , lastOutput = Nothing
  , lastError = Nothing
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  MoveUp -> model { selected = max 0 (selected model - 1) }
  MoveDown -> model { selected = min (length commands - 1) (selected model + 1) }
  Execute -> model { lastOutput = Nothing, lastError = Nothing }
  SetOutput out -> model { lastOutput = Just out }
  SetError err -> model { lastError = Just err }
  ClearOutput -> model { lastOutput = Nothing, lastError = Nothing }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp       -> MoveUp
  KeyDown     -> MoveDown
  KeyChar 'k' -> MoveUp
  KeyChar 'j' -> MoveDown
  KeyEnter    -> Execute
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground yellow

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground yellow <> padding 1 2

selectedStyle :: Style
selectedStyle = bold <> foreground green

commandNameStyle :: Style
commandNameStyle = bold

commandDescStyle :: Style
commandDescStyle = faint

outputLabelStyle :: Style
outputLabelStyle = foreground green

outputValueStyle :: Style
outputValueStyle = foreground cyan

errorLabelStyle :: Style
errorLabelStyle = foreground red

errorValueStyle :: Style
errorValueStyle = foreground red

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
      [ render titleStyle "EXEC COMMAND DEMO"
      , ""
      , "Select a command to run:"
      , ""
      , commandList
      , ""
      , resultSection
      , ""
      , render dimStyle "↑/k ↓/j: Navigate • Enter: Run • q: Quit"
      ]
    
    commandList = joinVertical posLeft $ zipWith renderCmd [0..] commands
    
    renderCmd :: Int -> Command -> BS.ByteString
    renderCmd idx cmd =
      let marker = if idx == selected model then render selectedStyle "▶ " else "  "
          name = render commandNameStyle (BS8.pack $ take 8 (cmdName cmd ++ replicate 8 ' '))
          desc = render commandDescStyle (BS8.pack (cmdDesc cmd))
      in marker <> name <> "  " <> desc
    
    resultSection = case (lastOutput model, lastError model) of
      (Nothing, Nothing) -> render dimStyle "Press Enter to run the selected command"
      (Just out, _) -> joinVertical posLeft
        [ render outputLabelStyle "Last output:"
        , render outputValueStyle (BS8.pack $ take 45 out)
        ]
      (Nothing, Just err) -> joinVertical posLeft
        [ render errorLabelStyle "Error:"
        , render errorValueStyle (BS8.pack $ take 45 err)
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
  
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  
  runLoop initModel oldAttrs
  
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== EXEC DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> TerminalAttributes -> IO ()
runLoop model oldAttrs = do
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
            InputKey ke -> do
              let msg = handleKey ke
              case msg of
                Execute -> do
                  -- Temporarily restore terminal and run command
                  let cmd = commands !! selected model
                  BS.hPut stdout Seq.showCursor
                  BS.hPut stdout Seq.disableAltScreen
                  hFlush stdout
                  setTerminalAttributes stdInput oldAttrs Immediately
                  
                  putStrLn $ "\nRunning: " ++ cmdExec cmd ++ "\n"
                  result <- try $ callCommand (cmdExec cmd)
                  
                  case result of
                    Left (e :: SomeException) -> do
                      putStrLn $ "\nError: " ++ show e
                      putStrLn "\nPress any key to continue..."
                      _ <- BS.hGetSome stdin 1
                      let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
                      setTerminalAttributes stdInput newAttrs Immediately
                      BS.hPut stdout Seq.enableAltScreen
                      BS.hPut stdout Seq.hideCursor
                      hFlush stdout
                      runLoop (update (SetError (show e)) model) oldAttrs
                    Right () -> do
                      putStrLn "\nCommand completed."
                      putStrLn "Press any key to continue..."
                      _ <- BS.hGetSome stdin 1
                      let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
                      setTerminalAttributes stdInput newAttrs Immediately
                      BS.hPut stdout Seq.enableAltScreen
                      BS.hPut stdout Seq.hideCursor
                      hFlush stdout
                      runLoop (update (SetOutput "Success") model) oldAttrs
                _ -> runLoop (update msg model) oldAttrs
            _ -> runLoop model oldAttrs
        else do
          threadDelay 16000
          runLoop model oldAttrs

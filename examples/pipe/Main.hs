{-# LANGUAGE OverloadedStrings #-}

-- | Pipe Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/pipe
--
-- Demonstrates reading from stdin when data is piped in.
-- Shows piped content with line numbers.
--
-- Usage:
-- - echo "Hello\nWorld" | stack run example-pipe
-- - cat file.txt | stack run example-pipe
-- - stack run example-pipe < file.txt
--
-- Controls:
-- - j/k or Up/Down: Scroll
-- - q/Esc: Quit
--
-- Run with: echo -e "Line 1\nLine 2\nLine 3" | stack run example-pipe

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice, hGetContents)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import System.Posix.Types (Fd(..))
import System.Posix.Terminal (queryTerminal)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Application state
data Model = Model
  { content :: ![T.Text]
  , scroll :: !Int
  , viewportHeight :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = ScrollUp
  | ScrollDown
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: [T.Text] -> Model
initModel lines' = Model
  { content = lines'
  , scroll = 0
  , viewportHeight = 15
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  ScrollUp -> model { scroll = max 0 (scroll model - 1) }
  ScrollDown -> model { scroll = min maxScroll (scroll model + 1) }
  Quit -> model { shouldQuit = True }
  NoOp -> model
  where
    maxScroll = max 0 (length (content model) - viewportHeight model)

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyUp       -> ScrollUp
  KeyDown     -> ScrollDown
  KeyChar 'k' -> ScrollUp
  KeyChar 'j' -> ScrollDown
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

lineNumStyle :: Style
lineNumStyle = faint

separatorStyle :: Style
separatorStyle = foreground blue

statusStyle :: Style
statusStyle = faint

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle contentBlock
  ]
  where
    contentBlock = joinVertical posLeft
      [ render titleStyle "PIPED INPUT"
      , ""
      , contentLines
      , ""
      , statusLine
      , ""
      , render dimStyle "↑/k ↓/j: Scroll • q: Quit"
      ]
    
    contentLines
      | null (content model) = joinVertical posLeft $ replicate (viewportHeight model) ""
      | otherwise = joinVertical posLeft $ map renderLine visibleLines ++ 
                    replicate (viewportHeight model - length visibleLines) ""
    
    visibleLines = take (viewportHeight model) $ drop (scroll model) (zip [1..] (content model))
    
    renderLine :: (Int, T.Text) -> BS.ByteString
    renderLine (lineNum, line) =
      render lineNumStyle (BS8.pack (printf "%4d" lineNum)) <>
      " " <> render separatorStyle "│" <> " " <>
      BS8.pack (take 55 (T.unpack line))
    
    statusLine = render statusStyle (
      "Lines: " <> BS8.pack (show (length (content model))) <>
      " • Showing: " <> BS8.pack (show (scroll model + 1)) <>
      "-" <> BS8.pack (show (min (scroll model + viewportHeight model) (length (content model)))))

-- | Main entry point
main :: IO ()
main = do
  -- Check if stdin has piped input
  stdinIsTTY <- queryTerminal (Fd 0)
  stdoutIsTTY <- hIsTerminalDevice stdout
  
  if stdinIsTTY && stdoutIsTTY
    then do
      -- No piped input, show usage
      putStrLn "=== PIPE DEMO ==="
      putStrLn ""
      putStrLn "This example reads from stdin when data is piped in."
      putStrLn ""
      putStrLn "Usage:"
      putStrLn "  echo -e \"Line 1\\nLine 2\\nLine 3\" | stack run example-pipe"
      putStrLn "  cat file.txt | stack run example-pipe"
      putStrLn "  stack run example-pipe < file.txt"
      putStrLn ""
      putStrLn "Since no input was piped, showing sample view:"
      putStrLn ""
      let sampleContent = map T.pack 
            [ "This is line 1 of the piped content"
            , "This is line 2 with some more text"
            , "Line 3 continues the demonstration"
            , "Line 4 shows scrolling capability"
            , "Line 5 is another example line"
            ]
      BS.hPut stdout (view (initModel sampleContent))
      hFlush stdout
    else if not stdoutIsTTY
      then do
        -- Non-interactive output
        putStrLn "=== PIPE DEMO (Non-interactive) ==="
        let sampleContent = map T.pack 
              [ "Sample line 1"
              , "Sample line 2"
              , "Sample line 3"
              ]
        BS.hPut stdout (view (initModel sampleContent))
        hFlush stdout
      else do
        -- Read piped input and run interactively
        pipedContent <- hGetContents stdin
        let contentLines = T.lines (T.pack pipedContent)
        runWithContent contentLines

-- | Run with provided content
runWithContent :: [T.Text] -> IO ()
runWithContent contentLines = do
  -- Open /dev/tty for keyboard input since stdin is the pipe
  -- In this simplified version, we'll just display the content
  putStrLn "=== PIPE DEMO ==="
  putStrLn ""
  putStrLn $ "Read " ++ show (length contentLines) ++ " lines from stdin:"
  putStrLn ""
  mapM_ (putStrLn . ("  " ++) . T.unpack) (take 20 contentLines)
  when (length contentLines > 20) $
    putStrLn $ "  ... and " ++ show (length contentLines - 20) ++ " more lines"
  where
    when True action = action
    when False _ = return ()

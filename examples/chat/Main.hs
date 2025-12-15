{-# LANGUAGE OverloadedStrings #-}

-- | Chat Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/chat
--
-- Demonstrates a chat-style interface with message bubbles,
-- text input, and scrolling history.
--
-- Controls:
-- - Type: Enter message
-- - Enter: Send message
-- - q (when input empty): Quit
--
-- Run with: stack run example-chat

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import qualified Data.List as L

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style hiding (reverse)
import qualified Fizz.Style as Style

-- | Message data
data Message = Message
  { msgSender :: !String
  , msgText :: !T.Text
  , msgTime :: !String
  , msgIsMe :: !Bool
  } deriving (Show)

-- | Application state
data Model = Model
  { messages :: ![Message]
  , inputText :: !T.Text
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = TypeChar Char
  | DeleteChar
  | SendMessage
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model with some sample messages
initModel :: Model
initModel = Model
  { messages = 
      [ Message "Alice" "Hey there! How's the project going?" "10:30" False
      , Message "You" "Pretty good! Just finishing up the tests." "10:31" True
      , Message "Alice" "Nice! Let me know if you need any help with the review." "10:32" False
      ]
  , inputText = ""
  , shouldQuit = False
  }

-- | Update function
update :: String -> Msg -> Model -> Model
update timestamp msg model = case msg of
  TypeChar c -> model { inputText = T.snoc (inputText model) c }
  DeleteChar -> model { inputText = if T.null (inputText model) then "" else T.init (inputText model) }
  SendMessage
    | T.null (inputText model) -> model
    | otherwise ->
        let newMsg = Message "You" (inputText model) timestamp True
        in model { messages = messages model ++ [newMsg], inputText = "" }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: Model -> KeyEvent -> Msg
handleKey model (KeyEvent key _mods) = case key of
  KeyEnter -> SendMessage
  KeyBackspace -> DeleteChar
  KeyChar 'q'
    | T.null (inputText model) -> Quit
    | otherwise -> TypeChar 'q'
  KeyChar c
    | c >= ' ' && c <= '~' -> TypeChar c
    | otherwise -> NoOp
  KeyEscape -> Quit
  _ -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

myBubbleStyle :: Style
myBubbleStyle = background blue <> foreground white

otherBubbleStyle :: Style
otherBubbleStyle = background white <> foreground black

senderStyle :: Style
senderStyle = faint

timeStyle :: Style
timeStyle = faint

promptStyle :: Style
promptStyle = bold

cursorStyle :: Style
cursorStyle = Style.reverse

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
      [ render titleStyle "CHAT"
      , ""
      , messageArea
      , ""
      , inputArea
      , ""
      , render dimStyle "Type message • Enter: Send • q (empty): Quit"
      ]
    
    messageArea = joinVertical posLeft $ map renderMessage (take 10 $ L.reverse $ messages model)
    
    renderMessage :: Message -> BS.ByteString
    renderMessage msg
      | msgIsMe msg = joinHorizontal posTop
          [ render senderStyle (BS8.pack (msgSender msg ++ " "))
          , render myBubbleStyle (" " <> TE.encodeUtf8 (msgText msg) <> " ")
          , " "
          , render timeStyle (BS8.pack (msgTime msg))
          ]
      | otherwise = joinHorizontal posTop
          [ render senderStyle (BS8.pack (msgSender msg ++ " "))
          , render otherBubbleStyle (" " <> TE.encodeUtf8 (msgText msg) <> " ")
          , " "
          , render timeStyle (BS8.pack (msgTime msg))
          ]
    
    inputArea = render promptStyle "> " <> TE.encodeUtf8 (inputText model) <> render cursorStyle " "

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
  putStrLn "=== CHAT DEMO (Non-interactive) ==="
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
          now <- getCurrentTime
          let timestamp = formatTime defaultTimeLocale "%H:%M" now
          case parseInput c of
            InputKey ke -> runLoop (update timestamp (handleKey model ke) model)
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model

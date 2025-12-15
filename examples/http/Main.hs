{-# LANGUAGE OverloadedStrings #-}

-- | HTTP Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/http
--
-- Demonstrates fetching data from a URL with loading states
-- and error handling.
--
-- Controls:
-- - r: Retry fetch
-- - q/Esc: Quit
--
-- Run with: stack run example-http

module Main (main) where

import Control.Concurrent (threadDelay, forkIO, MVar, newEmptyMVar, putMVar, tryTakeMVar)
import Control.Exception (try, SomeException)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import qualified Network.HTTP.Types.Status as HTTP
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Status response from the API
data Status = Status
  { statusCode :: !Int
  , statusDesc :: !String
  } deriving (Show)

-- | Loading state
data LoadState
  = Loading
  | Loaded !Status
  | Failed !String
  deriving (Show)

-- | Application state
data Model = Model
  { loadState :: !LoadState
  , animFrame :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = StartFetch
  | FetchResult (Either String Status)
  | Tick
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { loadState = Loading
  , animFrame = 0
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  StartFetch -> model { loadState = Loading }
  FetchResult (Right status) -> model { loadState = Loaded status }
  FetchResult (Left err) -> model { loadState = Failed err }
  Tick -> model { animFrame = (animFrame model + 1) `mod` 10 }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyChar 'r' -> StartFetch
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Spinner frames
spinnerFrames :: [BS.ByteString]
spinnerFrames = map Seq.utf8 ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

urlStyle :: Style
urlStyle = foreground cyan

spinnerStyle :: Style
spinnerStyle = foreground yellow

successStyle :: Style
successStyle = bold <> foreground green

errorStyle :: Style
errorStyle = bold <> foreground red

resultStyle :: Style
resultStyle = foreground cyan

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
      [ render titleStyle "HTTP FETCH DEMO"
      , ""
      , "Fetching: " <> render urlStyle "httpstat.us/200"
      , ""
      , statusContent
      , ""
      , render dimStyle "r: Retry • q: Quit"
      ]
    
    statusContent = case loadState model of
      Loading -> joinVertical posLeft
        [ "Status: " <> render spinnerStyle (spinnerFrames !! animFrame model) <> " Loading..."
        ]
      Loaded status -> joinVertical posLeft
        [ "Status: " <> render successStyle "✓ Success"
        , ""
        , "Response: " <> render resultStyle (BS8.pack $ show (statusCode status) ++ " " ++ statusDesc status)
        ]
      Failed err -> joinVertical posLeft
        [ "Status: " <> render errorStyle "✗ Failed"
        , ""
        , "Error: " <> render errorStyle (BS8.pack $ take 35 err)
        ]

-- | Perform the HTTP fetch
fetchStatus :: IO (Either String Status)
fetchStatus = do
  result <- try $ do
    manager <- newManager tlsManagerSettings
    request <- parseRequest "https://httpstat.us/200"
    response <- httpLbs request manager
    let status = responseStatus response
    return $ Status (HTTP.statusCode status) (BS8.unpack $ HTTP.statusMessage status)
  case result of
    Left (e :: SomeException) -> return $ Left (show e)
    Right status -> return $ Right status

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
  
  -- Start the fetch in background
  resultVar <- newEmptyMVar
  _ <- forkIO $ do
    result <- fetchStatus
    putMVar resultVar result
  
  runLoop initModel resultVar
  
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== HTTP DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "Loading state:"
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn ""
  putStrLn "Success state:"
  BS.hPut stdout (view initModel { loadState = Loaded (Status 200 "OK") })
  hFlush stdout
  putStrLn ""
  putStrLn "Error state:"
  BS.hPut stdout (view initModel { loadState = Failed "Connection timeout" })
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> MVar (Either String Status) -> IO ()
runLoop model resultVar = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else do
      -- Check for HTTP result
      maybeResult <- tryTakeMVar resultVar
      let model' = case maybeResult of
            Just result -> update (FetchResult result) model
            Nothing -> model
      
      -- Check for input
      hasInput <- hReady stdin
      model'' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> 
              let msg = handleKey ke
              in case msg of
                StartFetch -> do
                  _ <- forkIO $ do
                    result <- fetchStatus
                    putMVar resultVar result
                  return (update StartFetch model')
                _ -> return (update msg model')
            _ -> return model'
        else return model'
      
      -- Tick for animation
      threadDelay 80000
      runLoop (update Tick model'') resultVar

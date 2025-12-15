{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Test.Driver
-- Description : PTY-based test driver for end-to-end TUI testing
-- License     : BSD-3-Clause
--
-- @GoRef github.com/knz/catwalk
--
-- This module provides a PTY-based test driver for end-to-end testing
-- of Hex TUI applications. It spawns the application in a pseudo-terminal
-- and allows scripted interaction.
--
-- = Usage
--
-- @
-- testApp :: IO ()
-- testApp = withTestDriver "./my-app" $ \driver -> do
--   -- Wait for initial render
--   waitFor driver "Welcome"
--   
--   -- Send keystrokes
--   typeText driver "hello"
--   pressKey driver "enter"
--   
--   -- Verify output
--   assertContains driver "You typed: hello"
--   
--   -- Exit
--   pressKey driver "ctrl+c"
-- @

module Fizz.Test.Driver
  ( -- * Driver Types
    TestDriver(..)
  , DriverConfig(..)
  , defaultDriverConfig
  
    -- * Creating Drivers
  , withTestDriver
  , withTestDriverConfig
  , startDriver
  , stopDriver
  
    -- * Sending Input
  , typeText
  , typeTextSlow
  , pressKey
  , pressKeys
  , sendRawBytes
  , sendCtrlC
  , sendCtrlD
  
    -- * Reading Output
  , readOutput
  , readOutputUntil
  , readAllOutput
  , clearOutput
  
    -- * Assertions
  , waitFor
  , waitForMs
  , assertContains
  , assertNotContains
  , assertMatches
  , expectSnapshot
  
    -- * Key Names
    -- | Special key names for 'pressKey':
    --
    -- * @"enter"@ - Enter key
    -- * @"tab"@ - Tab key
    -- * @"escape"@ or @"esc"@ - Escape key
    -- * @"backspace"@ - Backspace key
    -- * @"delete"@ - Delete key
    -- * @"up"@, @"down"@, @"left"@, @"right"@ - Arrow keys
    -- * @"home"@, @"end"@ - Home/End keys
    -- * @"pageup"@, @"pagedown"@ - Page Up/Down
    -- * @"f1"@ through @"f12"@ - Function keys
    -- * @"ctrl+a"@ through @"ctrl+z"@ - Control + letter
    -- * @"space"@ - Space bar
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Exception (bracket, SomeException, try)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (ord, toLower)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist, createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.Process
import System.Posix.Pty (Pty, spawnWithPty, closePty, readPty, writePty)

-- * Driver Types

-- | Configuration for the test driver
data DriverConfig = DriverConfig
  { dcWidth       :: !Int           -- ^ Terminal width (default: 80)
  , dcHeight      :: !Int           -- ^ Terminal height (default: 24)
  , dcTimeout     :: !Int           -- ^ Default timeout in milliseconds (default: 5000)
  , dcSlowTyping  :: !Int           -- ^ Delay between chars in slow mode (microseconds)
  , dcEnv         :: [(String, String)]  -- ^ Extra environment variables
  } deriving (Show, Eq)

-- | Default driver configuration
defaultDriverConfig :: DriverConfig
defaultDriverConfig = DriverConfig
  { dcWidth = 80
  , dcHeight = 24
  , dcTimeout = 5000
  , dcSlowTyping = 50000  -- 50ms between characters
  , dcEnv = []
  }

-- | Handle to a running test driver
data TestDriver = TestDriver
  { tdPty         :: Pty
  , tdProcess     :: ProcessHandle
  , tdOutputBuf   :: IORef ByteString
  , tdReaderTid   :: ThreadId
  , tdConfig      :: DriverConfig
  }

-- * Creating Drivers

-- | Run a test with a driver, cleaning up afterwards
withTestDriver
  :: FilePath           -- ^ Path to executable
  -> (TestDriver -> IO a)
  -> IO a
withTestDriver exe = withTestDriverConfig exe [] defaultDriverConfig

-- | Run a test with custom arguments and config
withTestDriverConfig
  :: FilePath
  -> [String]           -- ^ Arguments
  -> DriverConfig
  -> (TestDriver -> IO a)
  -> IO a
withTestDriverConfig exe args config action = 
  bracket (startDriver exe args config) stopDriver action

-- | Start a test driver
startDriver :: FilePath -> [String] -> DriverConfig -> IO TestDriver
startDriver exe args DriverConfig{..} = do
  -- Create PTY and spawn process
  (pty, ph) <- spawnWithPty 
    (Just (dcEnv ++ [("TERM", "xterm-256color")]))
    True
    exe
    args
    (dcWidth, dcHeight)
  
  -- Set up output buffer
  outputBuf <- newIORef ""
  
  -- Start reader thread
  readerTid <- forkIO $ ptyReaderThread pty outputBuf
  
  pure TestDriver
    { tdPty = pty
    , tdProcess = ph
    , tdOutputBuf = outputBuf
    , tdReaderTid = readerTid
    , tdConfig = DriverConfig{..}
    }

-- | Stop the driver and clean up
stopDriver :: TestDriver -> IO ()
stopDriver TestDriver{..} = do
  -- Kill the reader thread
  killThread tdReaderTid
  
  -- Terminate the process
  terminateProcess tdProcess
  void $ waitForProcess tdProcess
  
  -- Close the PTY
  closePty tdPty

-- | Background thread that reads PTY output
ptyReaderThread :: Pty -> IORef ByteString -> IO ()
ptyReaderThread pty bufRef = go
  where
    go = do
      result <- try (readPty pty)
      case result of
        Left (_ :: SomeException) -> pure ()  -- PTY closed
        Right bs -> do
          unless (BS.null bs) $ do
            modifyIORef' bufRef (<> bs)
          threadDelay 1000  -- Small delay to prevent busy-waiting
          go

-- * Sending Input

-- | Type text character by character
typeText :: TestDriver -> Text -> IO ()
typeText TestDriver{..} txt = 
  writePty tdPty (TE.encodeUtf8 txt)

-- | Type text slowly (for apps that need time to process each char)
typeTextSlow :: TestDriver -> Text -> IO ()
typeTextSlow TestDriver{..} txt = 
  mapM_ typeChar (T.unpack txt)
  where
    typeChar c = do
      writePty tdPty (BS8.singleton c)
      threadDelay (dcSlowTyping tdConfig)

-- | Press a named key
pressKey :: TestDriver -> String -> IO ()
pressKey TestDriver{..} key = 
  writePty tdPty (keyToBytes key)

-- | Press multiple keys in sequence
pressKeys :: TestDriver -> [String] -> IO ()
pressKeys td = mapM_ (pressKey td)

-- | Send raw bytes to the PTY
sendRawBytes :: TestDriver -> ByteString -> IO ()
sendRawBytes TestDriver{..} = writePty tdPty

-- | Send Ctrl+C (interrupt)
sendCtrlC :: TestDriver -> IO ()
sendCtrlC td = pressKey td "ctrl+c"

-- | Send Ctrl+D (EOF)
sendCtrlD :: TestDriver -> IO ()
sendCtrlD td = pressKey td "ctrl+d"

-- | Convert a key name to its escape sequence
keyToBytes :: String -> ByteString
keyToBytes key = case map toLower key of
  "enter"     -> "\r"
  "return"    -> "\r"
  "tab"       -> "\t"
  "escape"    -> "\ESC"
  "esc"       -> "\ESC"
  "backspace" -> "\DEL"
  "delete"    -> "\ESC[3~"
  "up"        -> "\ESC[A"
  "down"      -> "\ESC[B"
  "right"     -> "\ESC[C"
  "left"      -> "\ESC[D"
  "home"      -> "\ESC[H"
  "end"       -> "\ESC[F"
  "pageup"    -> "\ESC[5~"
  "pagedown"  -> "\ESC[6~"
  "insert"    -> "\ESC[2~"
  "space"     -> " "
  "f1"        -> "\ESCOP"
  "f2"        -> "\ESCOQ"
  "f3"        -> "\ESCOR"
  "f4"        -> "\ESCOS"
  "f5"        -> "\ESC[15~"
  "f6"        -> "\ESC[17~"
  "f7"        -> "\ESC[18~"
  "f8"        -> "\ESC[19~"
  "f9"        -> "\ESC[20~"
  "f10"       -> "\ESC[21~"
  "f11"       -> "\ESC[23~"
  "f12"       -> "\ESC[24~"
  -- Ctrl + letter
  ('c':'t':'r':'l':'+':c:[]) -> BS8.singleton (toEnum (ord c - ord 'a' + 1))
  -- Single character
  [c]         -> BS8.singleton c
  -- Unknown
  _           -> ""

-- * Reading Output

-- | Read current output buffer
readOutput :: TestDriver -> IO ByteString
readOutput TestDriver{..} = readIORef tdOutputBuf

-- | Read output until a specific string appears or timeout
readOutputUntil
  :: Int                -- ^ Timeout in milliseconds
  -> ByteString         -- ^ String to wait for
  -> TestDriver
  -> IO (Maybe ByteString)
readOutputUntil timeoutMs needle td = go timeoutMs
  where
    go remaining
      | remaining <= 0 = do
          -- Return what we have, even if needle not found
          output <- readOutput td
          pure (if BS.isInfixOf needle output then Just output else Nothing)
      | otherwise = do
          output <- readOutput td
          if BS.isInfixOf needle output
            then pure (Just output)
            else do
              threadDelay 10000  -- 10ms
              go (remaining - 10)

-- | Read all accumulated output
readAllOutput :: TestDriver -> IO ByteString
readAllOutput = readOutput

-- | Clear the output buffer
clearOutput :: TestDriver -> IO ()
clearOutput TestDriver{..} = writeIORef tdOutputBuf ""

-- * Assertions

-- | Wait for a string to appear in output (uses default timeout)
waitFor :: TestDriver -> ByteString -> IO Bool
waitFor td@TestDriver{..} needle = 
  waitForMs (dcTimeout tdConfig) td needle

-- | Wait for a string with custom timeout
waitForMs :: Int -> TestDriver -> ByteString -> IO Bool
waitForMs timeoutMs td needle = do
  result <- readOutputUntil timeoutMs needle td
  pure $ case result of
    Just _ -> True
    Nothing -> False

-- | Assert that output contains a string
assertContains :: TestDriver -> ByteString -> IO Bool
assertContains td needle = do
  output <- readOutput td
  pure $ BS.isInfixOf needle output

-- | Assert that output does NOT contain a string
assertNotContains :: TestDriver -> ByteString -> IO Bool
assertNotContains td needle = do
  output <- readOutput td
  pure $ not (BS.isInfixOf needle output)

-- | Assert that output matches a predicate
assertMatches :: TestDriver -> (ByteString -> Bool) -> IO Bool
assertMatches td predicate = do
  output <- readOutput td
  pure $ predicate output

-- | Compare output against a golden file
expectSnapshot :: FilePath -> TestDriver -> IO (Either String ())
expectSnapshot path td = do
  actual <- readOutput td
  -- Strip ANSI sequences for comparison (optional)
  exists <- doesFileExist path
  if exists
    then do
      expected <- BS.readFile path
      if expected == actual
        then pure (Right ())
        else pure $ Left $ unlines
          [ "Snapshot mismatch: " ++ path
          , "Expected:"
          , BS8.unpack expected
          , "Actual:"
          , BS8.unpack actual
          ]
    else do
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path actual
      pure (Right ())


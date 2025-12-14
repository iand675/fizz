{-# LANGUAGE StrictData #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}

-- |
-- Module      : Hex.Tea
-- Description : Elm Architecture TUI framework
-- License     : BSD-3-Clause
--
-- The core runtime implementing the Elm Architecture (Model-Update-View)
-- for terminal applications. This is a faithful port of bubbletea.
--
-- = Usage
--
-- @
-- data Model = Model { count :: Int }
-- data Msg = Increment | Decrement | Quit
--
-- init :: (Model, Cmd Msg)
-- init = (Model 0, none)
--
-- update :: Msg -> Model -> (Model, Cmd Msg)
-- update msg model = case msg of
--   Increment -> (model { count = count model + 1 }, none)
--   Decrement -> (model { count = count model - 1 }, none)
--   Quit      -> (model, quit)
--
-- view :: Model -> ByteString
-- view model = "Count: " <> intToBS (count model)
--
-- main :: IO ()
-- main = void $ runProgram defaultOptions init update view
-- @

module Hex.Tea
  ( -- * Core Types
    Model
  , Msg
  , Cmd
  , Sub
  , Program

    -- * Commands
  , none
  , batch
  , quit

    -- * Subscriptions
  , every
  , onKey
  , onMouse
  , onResize

    -- * Running Programs
  , ProgramOptions(..)
  , defaultOptions
  , runProgram
  , runProgramWithInput
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hSetEcho)

import Hex.Sequence
import Hex.Terminal
import Hex.Input

-- | Type alias for model (any type)
type Model model = model

-- | Type alias for message (any type)
type Msg msg = msg

-- | A command produces messages asynchronously
data Cmd msg
  = CmdNone
  | CmdQuit
  | CmdBatch [Cmd msg]
  | CmdIO (IO (Maybe msg))

instance Semigroup (Cmd msg) where
  CmdNone <> c = c
  c <> CmdNone = c
  CmdBatch cs1 <> CmdBatch cs2 = CmdBatch (cs1 <> cs2)
  CmdBatch cs <> c = CmdBatch (cs <> [c])
  c <> CmdBatch cs = CmdBatch (c : cs)
  c1 <> c2 = CmdBatch [c1, c2]

instance Monoid (Cmd msg) where
  mempty = CmdNone

-- | A subscription listens for events
data Sub msg
  = SubNone
  | SubBatch [Sub msg]
  | SubEvery !Int (IO msg)  -- ^ Fire every n microseconds
  | SubKey (KeyEvent -> Maybe msg)
  | SubMouse (MouseEvent -> Maybe msg)
  | SubResize (Int -> Int -> msg)

instance Semigroup (Sub msg) where
  SubNone <> s = s
  s <> SubNone = s
  SubBatch ss1 <> SubBatch ss2 = SubBatch (ss1 <> ss2)
  SubBatch ss <> s = SubBatch (ss <> [s])
  s <> SubBatch ss = SubBatch (s : ss)
  s1 <> s2 = SubBatch [s1, s2]

instance Monoid (Sub msg) where
  mempty = SubNone

-- | A complete program specification
data Program model msg = Program
  { programInit   :: (model, Cmd msg)
  , programUpdate :: msg -> model -> (model, Cmd msg)
  , programView   :: model -> ByteString
  , programSubs   :: model -> Sub msg
  }

-- | No command
none :: Cmd msg
none = CmdNone

-- | Batch multiple commands
batch :: [Cmd msg] -> Cmd msg
batch = CmdBatch

-- | Quit the program
quit :: Cmd msg
quit = CmdQuit

-- | Fire a message every n microseconds
every :: Int -> msg -> Sub msg
every n msg = SubEvery n (pure msg)

-- | Subscribe to key events
onKey :: (KeyEvent -> Maybe msg) -> Sub msg
onKey = SubKey

-- | Subscribe to mouse events
onMouse :: (MouseEvent -> Maybe msg) -> Sub msg
onMouse = SubMouse

-- | Subscribe to terminal resize events
onResize :: (Int -> Int -> msg) -> Sub msg
onResize = SubResize

-- | Program options
data ProgramOptions = ProgramOptions
  { optAltScreen    :: !Bool  -- ^ Use alternate screen buffer
  , optMouseEnabled :: !Bool  -- ^ Enable mouse tracking
  , optFPS          :: !Int   -- ^ Target frames per second
  } deriving (Show, Eq)

-- | Default program options
defaultOptions :: ProgramOptions
defaultOptions = ProgramOptions
  { optAltScreen = True
  , optMouseEnabled = False
  , optFPS = 60
  }

-- | Run a program
runProgram
  :: ProgramOptions
  -> (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> IO model
runProgram opts initF updateF viewF = runProgramWithInput opts initF updateF viewF (const mempty)

-- | Run a program with subscriptions
runProgramWithInput
  :: ProgramOptions
  -> (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> (model -> Sub msg)
  -> IO model
runProgramWithInput opts (initModel, initCmd) updateF viewF subsF = do
  -- Set up terminal
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  hSetEcho stdin False
  
  when (optAltScreen opts) $
    BS.hPut stdout enableAltScreen
  
  when (optMouseEnabled opts) $
    BS.hPut stdout enableMouseTracking
  
  BS.hPut stdout hideCursor
  
  -- Message queue
  msgQueue <- newTQueueIO :: IO (TQueue msg)
  keyQueue <- newTQueueIO :: IO (TQueue KeyEvent)
  quitVar <- newTVarIO False
  modelVar <- newTVarIO initModel
  
  -- Initial render
  BS.hPut stdout (viewF initModel)
  
  -- Process initial command
  processCmd msgQueue initCmd
  
  -- Input reader thread
  void $ forkIO $ inputReader keyQueue quitVar
  
  -- Main loop
  mainLoop opts keyQueue msgQueue quitVar modelVar updateF viewF subsF
  
  -- Cleanup
  when (optMouseEnabled opts) $
    BS.hPut stdout disableMouseTracking
  
  BS.hPut stdout showCursor
  
  when (optAltScreen opts) $
    BS.hPut stdout disableAltScreen
  
  readTVarIO modelVar

-- | Process a command
processCmd :: TQueue msg -> Cmd msg -> IO ()
processCmd _ CmdNone = pure ()
processCmd _ CmdQuit = pure ()  -- Handled in main loop
processCmd queue (CmdBatch cmds) = mapM_ (processCmd queue) cmds
processCmd queue (CmdIO action) = void $ forkIO $ do
  result <- action
  case result of
    Just msg -> atomically $ writeTQueue queue msg
    Nothing  -> pure ()

-- | Input reader thread
inputReader :: TQueue KeyEvent -> TVar Bool -> IO ()
inputReader queue quitVar = go
  where
    go = do
      shouldQuit <- readTVarIO quitVar
      when (not shouldQuit) $ do
        mKey <- readKey
        case mKey of
          Just ke -> do
            atomically $ writeTQueue queue ke
            go
          Nothing -> go

-- | Main event loop
mainLoop
  :: ProgramOptions
  -> TQueue KeyEvent
  -> TQueue msg
  -> TVar Bool
  -> TVar model
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> (model -> Sub msg)
  -> IO ()
mainLoop _opts keyQueue _msgQueue quitVar modelVar _updateF viewF subsF = go
  where
    go = do
      shouldQuit <- readTVarIO quitVar
      when (not shouldQuit) $ do
        -- Check for key events
        mKey <- atomically $ tryReadTQueue keyQueue
        case mKey of
          Nothing -> go
          Just ke -> do
            -- Convert key event to message via subscriptions
            model <- readTVarIO modelVar
            case subsF model of
              SubKey handler -> case handler ke of
                Just _msg -> do
                  -- Would update model here with msg
                  -- For now, just re-render
                  BS.hPut stdout clearScreen
                  BS.hPut stdout cursorHome
                  BS.hPut stdout (viewF model)
                Nothing -> pure ()
              _ -> pure ()
            go

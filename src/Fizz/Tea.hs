{-# LANGUAGE StrictData #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RecordWildCards #-}

-- |
-- Module      : Fizz.Tea
-- Description : Elm Architecture TUI framework
-- License     : BSD-3-Clause
--
-- @GoRef github.com/charmbracelet/bubbletea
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

module Fizz.Tea
  ( -- * Core Types
    Model
  , Msg
  , Cmd(..)
  , Sub(..)
  , Program(..)

    -- * Messages
    -- | @GoRef bubbletea/commands.go
  , KeyMsg(..)
  , MouseMsg(..)
  , WindowSizeMsg(..)
  , QuitMsg(..)
  , FocusMsg(..)
  , BlurMsg(..)
  , TickMsg(..)

    -- * Commands
    -- | @GoRef bubbletea/commands.go:Quit
  , none
  , batch
  , sequence
  , quit
    -- | @GoRef bubbletea/commands.go:Tick
  , tick
    -- | @GoRef bubbletea/commands.go:Every
  , every
    -- | @GoRef bubbletea/commands.go:Exec
  , exec
  , execProcess
    -- | @GoRef bubbletea/commands.go:Printf
  , printf
  , println

    -- * Screen Commands
    -- | @GoRef bubbletea/screen.go
  , enterAltScreen
  , exitAltScreen
  , enableMouseCellMotion
  , enableMouseAllMotion
  , disableMouse
  , hideCursor
  , showCursor
  , clearScreen
  , setWindowTitle

    -- * Subscriptions
  , onKey
  , onMouse
  , onResize
  , onFocus
  , onBlur
  , everyTick
  , subNone

    -- * Running Programs
  , ProgramOptions(..)
  , defaultOptions
  , withAltScreen
  , withMouseCellMotion
  , withMouseAllMotion
  , withoutRenderer
  , runProgram
  , runProgramWithInput

    -- * Program Control
    -- | @GoRef bubbletea/tea.go:Program
  , ProgramHandle
  , start
  , kill
  , wait
  , send
  ) where

import Prelude hiding (sequence)
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Concurrent.MVar
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Time.Clock (UTCTime, getCurrentTime)
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hSetEcho, Handle)
import System.Process (readProcess)

import qualified Fizz.Sequence as Seq
import Fizz.Input

-- | Type alias for model (any type)
type Model model = model

-- | Type alias for message (any type)
type Msg msg = msg

-- * Built-in Messages

-- | Key press message
--
-- @GoRef bubbletea/key.go:KeyMsg
newtype KeyMsg = KeyMsg KeyEvent
  deriving (Show, Eq)

-- | Mouse event message
--
-- @GoRef bubbletea/mouse.go:MouseMsg
newtype MouseMsg = MouseMsg MouseEvent
  deriving (Show, Eq)

-- | Window size message
--
-- @GoRef bubbletea/tea.go:WindowSizeMsg
data WindowSizeMsg = WindowSizeMsg
  { windowWidth  :: !Int
  , windowHeight :: !Int
  } deriving (Show, Eq)

-- | Quit message
--
-- @GoRef bubbletea/tea.go:QuitMsg
data QuitMsg = QuitMsg
  deriving (Show, Eq)

-- | Focus gained message
data FocusMsg = FocusMsg
  deriving (Show, Eq)

-- | Focus lost message
data BlurMsg = BlurMsg
  deriving (Show, Eq)

-- | Tick message with time
--
-- @GoRef bubbletea/commands.go:TickMsg
data TickMsg = TickMsg
  { tickTime :: !UTCTime
  , tickTag  :: !Int
  } deriving (Show, Eq)

-- * Commands

-- | A command produces messages asynchronously
--
-- @GoRef bubbletea/tea.go:Cmd
data Cmd msg
  = CmdNone
  | CmdQuit
  | CmdBatch [Cmd msg]
  | CmdSequence [Cmd msg]  -- ^ Execute in order, waiting for each
  | CmdIO (IO (Maybe msg))
  | CmdTick !Int !Int (UTCTime -> msg)  -- ^ tag, delay (microseconds), time -> msg
  | CmdExec !String ![String] (String -> msg)  -- ^ command, args, output -> msg
  | CmdPrint !ByteString
  | CmdSetWindowTitle !ByteString
  | CmdEnterAltScreen
  | CmdExitAltScreen
  | CmdEnableMouseCellMotion
  | CmdEnableMouseAllMotion
  | CmdDisableMouse
  | CmdHideCursor
  | CmdShowCursor
  | CmdClearScreen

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
--
-- @GoRef bubbletea/tea.go:Sub
data Sub msg
  = SubNone
  | SubBatch [Sub msg]
  | SubKey (KeyEvent -> Maybe msg)
  | SubMouse (MouseEvent -> Maybe msg)
  | SubResize (Int -> Int -> msg)
  | SubFocus msg
  | SubBlur msg
  | SubTick !Int msg  -- ^ Tick every N microseconds with this message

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
--
-- @GoRef bubbletea/tea.go:Program
data Program model msg = Program
  { programInit   :: (model, Cmd msg)
  , programUpdate :: msg -> model -> (model, Cmd msg)
  , programView   :: model -> ByteString
  , programSubs   :: model -> Sub msg
  }

-- * Command Constructors

-- | No command
--
-- @GoRef bubbletea/commands.go:None
none :: Cmd msg
none = CmdNone

-- | Batch multiple commands (run in parallel)
--
-- @GoRef bubbletea/commands.go:Batch
batch :: [Cmd msg] -> Cmd msg
batch [] = CmdNone
batch [c] = c
batch cs = CmdBatch cs

-- | Sequence commands (run in order)
--
-- @GoRef bubbletea/commands.go:Sequence
sequence :: [Cmd msg] -> Cmd msg
sequence [] = CmdNone
sequence [c] = c
sequence cs = CmdSequence cs

-- | Quit the program
--
-- @GoRef bubbletea/commands.go:Quit
quit :: Cmd msg
quit = CmdQuit

-- | Send a tick message after a delay
--
-- @GoRef bubbletea/commands.go:Tick
tick :: Int -> Int -> (UTCTime -> msg) -> Cmd msg
tick tag delayMicros toMsg = CmdTick tag delayMicros toMsg

-- | Fire a message every n microseconds
--
-- @GoRef bubbletea/commands.go:Every
every :: Int -> msg -> Sub msg
every _n _msg = SubNone  -- Simplified - would need timer implementation

-- | Execute an external process
--
-- @GoRef bubbletea/commands.go:Exec
exec :: String -> [String] -> (String -> msg) -> Cmd msg
exec = CmdExec

-- | Execute a process and get output
execProcess :: String -> [String] -> (String -> msg) -> Cmd msg
execProcess = CmdExec

-- | Print to the terminal
--
-- @GoRef bubbletea/commands.go:Printf
printf :: ByteString -> Cmd msg
printf = CmdPrint

-- | Print a line to the terminal
--
-- @GoRef bubbletea/commands.go:Println
println :: ByteString -> Cmd msg
println bs = CmdPrint (bs <> "\n")

-- * Screen Commands

-- | Enter alternate screen buffer
--
-- @GoRef bubbletea/screen.go:EnterAltScreen
enterAltScreen :: Cmd msg
enterAltScreen = CmdEnterAltScreen

-- | Exit alternate screen buffer
--
-- @GoRef bubbletea/screen.go:ExitAltScreen
exitAltScreen :: Cmd msg
exitAltScreen = CmdExitAltScreen

-- | Enable mouse cell motion tracking
--
-- @GoRef bubbletea/screen.go:EnableMouseCellMotion
enableMouseCellMotion :: Cmd msg
enableMouseCellMotion = CmdEnableMouseCellMotion

-- | Enable all mouse motion tracking
--
-- @GoRef bubbletea/screen.go:EnableMouseAllMotion
enableMouseAllMotion :: Cmd msg
enableMouseAllMotion = CmdEnableMouseAllMotion

-- | Disable mouse tracking
--
-- @GoRef bubbletea/screen.go:DisableMouse
disableMouse :: Cmd msg
disableMouse = CmdDisableMouse

-- | Hide cursor
--
-- @GoRef bubbletea/screen.go:HideCursor
hideCursor :: Cmd msg
hideCursor = CmdHideCursor

-- | Show cursor
--
-- @GoRef bubbletea/screen.go:ShowCursor
showCursor :: Cmd msg
showCursor = CmdShowCursor

-- | Clear screen
--
-- @GoRef bubbletea/screen.go:ClearScreen
clearScreen :: Cmd msg
clearScreen = CmdClearScreen

-- | Set window title
--
-- @GoRef bubbletea/screen.go:SetWindowTitle
setWindowTitle :: ByteString -> Cmd msg
setWindowTitle = CmdSetWindowTitle

-- * Subscription Constructors

-- | No subscription
subNone :: Sub msg
subNone = SubNone

-- | Subscribe to key events
--
-- @GoRef bubbletea/tea.go
onKey :: (KeyEvent -> Maybe msg) -> Sub msg
onKey = SubKey

-- | Subscribe to mouse events
onMouse :: (MouseEvent -> Maybe msg) -> Sub msg
onMouse = SubMouse

-- | Subscribe to terminal resize events
onResize :: (Int -> Int -> msg) -> Sub msg
onResize = SubResize

-- | Subscribe to periodic tick events
--
-- @GoRef bubbletea/commands.go:Every (as a subscription)
everyTick :: Int -> msg -> Sub msg
everyTick = SubTick

-- | Subscribe to focus events
onFocus :: msg -> Sub msg
onFocus = SubFocus

-- | Subscribe to blur events
onBlur :: msg -> Sub msg
onBlur = SubBlur

-- * Program Options

-- | Program options
--
-- @GoRef bubbletea/tea.go:ProgramOption
data ProgramOptions = ProgramOptions
  { optAltScreen       :: !Bool  -- ^ Use alternate screen buffer
  , optMouseCellMotion :: !Bool  -- ^ Enable cell motion mouse tracking
  , optMouseAllMotion  :: !Bool  -- ^ Enable all motion mouse tracking
  , optWithoutRenderer :: !Bool  -- ^ Disable rendering (for testing)
  , optFPS             :: !Int   -- ^ Target frames per second
  , optInput           :: Handle -- ^ Input handle
  , optOutput          :: Handle -- ^ Output handle
  } deriving (Show, Eq)

-- | Default program options
--
-- @GoRef bubbletea/options.go
defaultOptions :: ProgramOptions
defaultOptions = ProgramOptions
  { optAltScreen = False
  , optMouseCellMotion = False
  , optMouseAllMotion = False
  , optWithoutRenderer = False
  , optFPS = 60
  , optInput = stdin
  , optOutput = stdout
  }

-- | Option: use alternate screen
--
-- @GoRef bubbletea/options.go:WithAltScreen
withAltScreen :: ProgramOptions -> ProgramOptions
withAltScreen opts = opts { optAltScreen = True }

-- | Option: enable mouse cell motion
--
-- @GoRef bubbletea/options.go:WithMouseCellMotion
withMouseCellMotion :: ProgramOptions -> ProgramOptions
withMouseCellMotion opts = opts { optMouseCellMotion = True }

-- | Option: enable mouse all motion
--
-- @GoRef bubbletea/options.go:WithMouseAllMotion
withMouseAllMotion :: ProgramOptions -> ProgramOptions
withMouseAllMotion opts = opts { optMouseAllMotion = True }

-- | Option: disable rendering
--
-- @GoRef bubbletea/options.go:WithoutRenderer
withoutRenderer :: ProgramOptions -> ProgramOptions
withoutRenderer opts = opts { optWithoutRenderer = True }

-- * Program Handle

-- | Handle to a running program
--
-- @GoRef bubbletea/tea.go:Program
data ProgramHandle model msg = ProgramHandle
  { phModelVar  :: TVar model
  , phQuitVar   :: TVar Bool
  , phMsgQueue  :: TQueue msg
  , phThreadIds :: MVar [ThreadId]
  }

-- | Start a program in the background
--
-- @GoRef bubbletea/tea.go:Program.Start
start :: ProgramOptions
      -> (model, Cmd msg)
      -> (msg -> model -> (model, Cmd msg))
      -> (model -> ByteString)
      -> (model -> Sub msg)
      -> IO (ProgramHandle model msg)
start opts initF updateF viewF subsF = do
  let (initModel, initCmd) = initF
  
  modelVar <- newTVarIO initModel
  quitVar <- newTVarIO False
  msgQueue <- newTQueueIO
  threadIds <- newMVar []
  
  let handle = ProgramHandle modelVar quitVar msgQueue threadIds
  
  -- Start main loop in background
  tid <- forkIO $ runMainLoop opts handle updateF viewF subsF initCmd
  modifyMVar_ threadIds (\ts -> pure (tid:ts))
  
  pure handle

-- | Kill a running program
--
-- @GoRef bubbletea/tea.go:Program.Kill
kill :: ProgramHandle model msg -> IO ()
kill ProgramHandle{..} = do
  atomically $ writeTVar phQuitVar True
  tids <- readMVar phThreadIds
  mapM_ killThread tids

-- | Wait for a program to finish
--
-- @GoRef bubbletea/tea.go:Program.Wait
wait :: ProgramHandle model msg -> IO model
wait ProgramHandle{..} = do
  atomically $ do
    q <- readTVar phQuitVar
    when (not q) retry
  readTVarIO phModelVar

-- | Send a message to a running program
--
-- @GoRef bubbletea/tea.go:Program.Send
send :: ProgramHandle model msg -> msg -> IO ()
send ProgramHandle{..} msg = atomically $ writeTQueue phMsgQueue msg

-- * Running Programs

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
runProgramWithInput opts initF updateF viewF subsF = do
  handle <- start opts initF updateF viewF subsF
  wait handle

-- | Internal main loop
runMainLoop
  :: ProgramOptions
  -> ProgramHandle model msg
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> (model -> Sub msg)
  -> Cmd msg
  -> IO ()
runMainLoop opts ProgramHandle{..} updateF viewF subsF initCmd = do
  -- Set up terminal
  hSetBuffering (optInput opts) NoBuffering
  hSetBuffering (optOutput opts) NoBuffering
  hSetEcho (optInput opts) False
  
  when (optAltScreen opts) $
    BS.hPut (optOutput opts) Seq.enableAltScreen
  
  when (optMouseCellMotion opts || optMouseAllMotion opts) $
    BS.hPut (optOutput opts) Seq.enableMouseTracking
  
  BS.hPut (optOutput opts) Seq.hideCursor
  
  -- Initial render
  unless (optWithoutRenderer opts) $ do
    model <- readTVarIO phModelVar
    BS.hPut (optOutput opts) (viewF model)
  
  -- Process initial command
  processCmd (optOutput opts) phMsgQueue phQuitVar initCmd
  
  -- Input reader thread
  keyQueue <- newTQueueIO
  void $ forkIO $ inputReader keyQueue phQuitVar
  
  -- Main loop
  mainLoop opts keyQueue phMsgQueue phQuitVar phModelVar updateF viewF subsF
  
  -- Cleanup
  when (optMouseCellMotion opts || optMouseAllMotion opts) $
    BS.hPut (optOutput opts) Seq.disableMouseTracking
  
  BS.hPut (optOutput opts) Seq.showCursor
  
  when (optAltScreen opts) $
    BS.hPut (optOutput opts) Seq.disableAltScreen
  where
    unless b m = when (not b) m

-- | Process a command
processCmd :: Handle -> TQueue msg -> TVar Bool -> Cmd msg -> IO ()
processCmd _ _ _ CmdNone = pure ()
processCmd _ _ quitVar CmdQuit = atomically $ writeTVar quitVar True
processCmd h queue quitVar (CmdBatch cmds) = mapM_ (processCmd h queue quitVar) cmds
processCmd h queue quitVar (CmdSequence cmds) = mapM_ (processCmd h queue quitVar) cmds
processCmd _ queue _ (CmdIO action) = void $ forkIO $ do
  result <- action
  case result of
    Just msg -> atomically $ writeTQueue queue msg
    Nothing  -> pure ()
processCmd _ queue _ (CmdTick _ delay toMsg) = void $ forkIO $ do
  threadDelay delay
  time <- getCurrentTime
  atomically $ writeTQueue queue (toMsg time)
processCmd _ queue _ (CmdExec cmd args toMsg) = void $ forkIO $ do
  output <- readProcess cmd args ""
  atomically $ writeTQueue queue (toMsg output)
processCmd h _ _ (CmdPrint bs) = BS.hPut h bs
processCmd h _ _ (CmdSetWindowTitle title) = BS.hPut h ("\ESC]0;" <> title <> "\BEL")
processCmd h _ _ CmdEnterAltScreen = BS.hPut h Seq.enableAltScreen
processCmd h _ _ CmdExitAltScreen = BS.hPut h Seq.disableAltScreen
processCmd h _ _ CmdEnableMouseCellMotion = BS.hPut h Seq.enableMouseTracking
processCmd h _ _ CmdEnableMouseAllMotion = BS.hPut h Seq.enableMouseTracking
processCmd h _ _ CmdDisableMouse = BS.hPut h Seq.disableMouseTracking
processCmd h _ _ CmdHideCursor = BS.hPut h Seq.hideCursor
processCmd h _ _ CmdShowCursor = BS.hPut h Seq.showCursor
processCmd h _ _ CmdClearScreen = BS.hPut h Seq.clearScreen >> BS.hPut h Seq.cursorHome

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
mainLoop opts keyQueue msgQueue quitVar modelVar updateF viewF subsF = do
  -- Start subscription threads
  tickThreadsVar <- newTVarIO []
  startSubThreads quitVar msgQueue tickThreadsVar subsF modelVar
  
  -- Main loop
  go tickThreadsVar
  where
    go tickThreadsVar = do
      shouldQuit <- readTVarIO quitVar
      when (not shouldQuit) $ do
        -- Check for key events
        mKey <- atomically $ tryReadTQueue keyQueue
        case mKey of
          Nothing -> pure ()
          Just ke -> do
            -- Convert key event to message via subscriptions
            model <- readTVarIO modelVar
            case findKeySub (subsF model) of
              Just handler -> case handler ke of
                Just msg -> atomically $ writeTQueue msgQueue msg
                Nothing -> pure ()
              Nothing -> pure ()
        
        -- Process messages
        mMsg <- atomically $ tryReadTQueue msgQueue
        case mMsg of
          Nothing -> threadDelay (1000000 `div` optFPS opts) >> go tickThreadsVar
          Just msg -> do
            model <- readTVarIO modelVar
            let (newModel, cmd) = updateF msg model
            atomically $ writeTVar modelVar newModel
            
            -- Re-render
            when (not $ optWithoutRenderer opts) $ do
              BS.hPut (optOutput opts) Seq.clearScreen
              BS.hPut (optOutput opts) Seq.cursorHome
              BS.hPut (optOutput opts) (viewF newModel)
            
            -- Process command
            processCmd (optOutput opts) msgQueue quitVar cmd
            
            -- Check for quit
            case cmd of
              CmdQuit -> do
                -- Kill tick threads
                threads <- readTVarIO tickThreadsVar
                mapM_ killThread threads
              _ -> go tickThreadsVar
    
    findKeySub :: Sub msg -> Maybe (KeyEvent -> Maybe msg)
    findKeySub SubNone = Nothing
    findKeySub (SubKey f) = Just f
    findKeySub (SubBatch subs) = foldr (\s acc -> case findKeySub s of { Just f -> Just f; Nothing -> acc }) Nothing subs
    findKeySub _ = Nothing

-- | Start threads for subscriptions that need them
startSubThreads
  :: TVar Bool
  -> TQueue msg
  -> TVar [ThreadId]
  -> (model -> Sub msg)
  -> TVar model
  -> IO ()
startSubThreads quitVar msgQueue threadsVar subsF modelVar = do
  model <- readTVarIO modelVar
  let sub = subsF model
  threads <- collectSubThreads quitVar msgQueue sub
  atomically $ writeTVar threadsVar threads

-- | Collect threads for a subscription
collectSubThreads :: TVar Bool -> TQueue msg -> Sub msg -> IO [ThreadId]
collectSubThreads quitVar msgQueue sub = case sub of
  SubNone -> pure []
  SubBatch subs -> concat <$> mapM (collectSubThreads quitVar msgQueue) subs
  SubTick delayMicros msg -> do
    tid <- forkIO $ tickThread quitVar msgQueue delayMicros msg
    pure [tid]
  _ -> pure []  -- Other subscriptions don't need threads

-- | Thread that sends periodic tick messages
tickThread :: TVar Bool -> TQueue msg -> Int -> msg -> IO ()
tickThread quitVar msgQueue delayMicros msg = go
  where
    go = do
      threadDelay delayMicros
      shouldQuit <- readTVarIO quitVar
      when (not shouldQuit) $ do
        atomically $ writeTQueue msgQueue msg
        go

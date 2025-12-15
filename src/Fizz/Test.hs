{-# LANGUAGE StrictData #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Test
-- Description : Testing utilities for Hex TUI applications
-- License     : BSD-3-Clause
--
-- @GoRef github.com/charmbracelet/x/exp/teatest
--
-- This module provides testing utilities for Hex TUI applications,
-- enabling both unit testing of pure logic and integration testing
-- of full program behavior.
--
-- = Testing Strategies
--
-- == 1. Pure Model Testing (Recommended for most cases)
--
-- Since Hex uses the Elm Architecture, the core logic is pure:
--
-- @
-- -- Test update function directly
-- testUpdate :: TestTree
-- testUpdate = testCase "increment increases count" $
--   let (newModel, _) = update Increment (Model 0)
--   in count newModel @?= 1
--
-- -- Test view function directly
-- testView :: TestTree
-- testView = testCase "view shows count" $
--   let output = view (Model 42)
--   in assertBool "Contains 42" $ BS.isInfixOf "42" output
-- @
--
-- == 2. Integration Testing with TestModel
--
-- For testing full program behavior:
--
-- @
-- testProgram :: IO ()
-- testProgram = do
--   tm <- newTestModel init update view
--   
--   -- Send messages and verify state
--   sendMsg tm Increment
--   model <- getModel tm
--   count model @?= 1
--   
--   -- Check rendered output
--   output <- getOutput tm
--   assertBool "Shows count" $ BS.isInfixOf "1" output
--   
--   -- Send key event
--   sendKey tm (KeyEvent (KeyChar 'q') noMod)
--   
--   -- Verify final state
--   finalModel <- finalModel tm
--   finished model @?= True
-- @
--
-- == 3. Golden Testing
--
-- For snapshot-based visual regression testing:
--
-- @
-- testGolden :: IO ()
-- testGolden = do
--   tm <- newTestModel init update view
--   sendMsgs tm [Increment, Increment, Increment]
--   goldenOutput "test/golden/counter-3.txt" tm
-- @
--
-- == 4. Property Testing with Hedgehog
--
-- Generate random input sequences:
--
-- @
-- prop_never_negative :: Property
-- prop_never_negative = property $ do
--   msgs <- forAll $ Gen.list (Range.linear 0 100) genMsg
--   let finalModel = runPure init update msgs
--   assert $ count finalModel >= 0
-- @

module Fizz.Test
  ( -- * Test Model
    TestModel
  , newTestModel
  , newTestModelWithSubs
  
    -- * Sending Input
  , sendMsg
  , sendMsgs
  , sendKey
  , sendKeys
  , sendMouse
  , sendText
  , sendLine
  , sendBytes
  
    -- * Getting State
  , getModel
  , getOutput
  , getOutputLines
  , getAllOutput
  , waitForOutput
  , waitForModel
  
    -- * Program Control
  , finalModel
  , finalOutput
  , isRunning
  , isDone
  
    -- * Pure Testing Utilities
  , runPure
  , runPureN
  , runPureWithCmds
  , collectOutputs
  
    -- * Golden Testing
  , goldenOutput
  , goldenCompare
  , assertOutputContains
  , assertOutputMatches
  
    -- * Input Generation (for property testing)
  , genKey
  , genKeyEvent
  , genPrintableChar
  , genControlKey
  , genArrowKey
  , genFunctionKey
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesFileExist, createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Fizz.Input
import Fizz.Tea hiding (send)

-- * Test Model

-- | A test model for running programs in a controlled environment
--
-- @GoRef x/exp/teatest/teatest.go:TestModel
data TestModel model msg = TestModel
  { tmModelVar  :: TVar model
  , tmOutputVar :: TVar [ByteString]
  , tmDoneVar   :: TVar Bool
  , tmMsgQueue  :: TQueue msg
  , tmUpdateF   :: msg -> model -> (model, Cmd msg)
  , tmViewF     :: model -> ByteString
  , tmSubsF     :: model -> Sub msg
  }

-- | Create a new test model
--
-- @GoRef x/exp/teatest/teatest.go:NewTestModel
newTestModel
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> IO (TestModel model msg)
newTestModel initF updateF viewF = 
  newTestModelWithSubs initF updateF viewF (const subNone)

-- | Create a new test model with subscriptions
newTestModelWithSubs
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> (model -> Sub msg)
  -> IO (TestModel model msg)
newTestModelWithSubs initF updateF viewF subsF = do
  let (initModel, _initCmd) = initF
  modelVar <- newTVarIO initModel
  outputVar <- newTVarIO [viewF initModel]  -- Initial render
  doneVar <- newTVarIO False
  msgQueue <- newTQueueIO
  
  pure TestModel
    { tmModelVar = modelVar
    , tmOutputVar = outputVar
    , tmDoneVar = doneVar
    , tmMsgQueue = msgQueue
    , tmUpdateF = updateF
    , tmViewF = viewF
    , tmSubsF = subsF
    }

-- * Sending Input

-- | Send a single message to the test model
--
-- @GoRef x/exp/teatest/teatest.go:TestModel.Send
sendMsg :: TestModel model msg -> msg -> IO ()
sendMsg TestModel{..} msg = do
  -- Update model
  model <- readTVarIO tmModelVar
  let (newModel, cmd) = tmUpdateF msg model
  atomically $ writeTVar tmModelVar newModel
  
  -- Capture output
  let output = tmViewF newModel
  atomically $ modifyTVar tmOutputVar (++ [output])
  
  -- Check for quit
  case cmd of
    CmdQuit -> atomically $ writeTVar tmDoneVar True
    _ -> pure ()

-- | Send multiple messages
sendMsgs :: TestModel model msg -> [msg] -> IO ()
sendMsgs tm = mapM_ (sendMsg tm)

-- | Send a key event (requires a way to convert KeyEvent to msg)
--
-- This is typically used with a key handler subscription
sendKey :: TestModel model msg -> KeyEvent -> IO ()
sendKey TestModel{..} ke = do
  model <- readTVarIO tmModelVar
  case findKeySub (tmSubsF model) of
    Just handler -> case handler ke of
      Just msg -> do
        let (newModel, cmd) = tmUpdateF msg model
        atomically $ writeTVar tmModelVar newModel
        let output = tmViewF newModel
        atomically $ modifyTVar tmOutputVar (++ [output])
        case cmd of
          CmdQuit -> atomically $ writeTVar tmDoneVar True
          _ -> pure ()
      Nothing -> pure ()
    Nothing -> pure ()
  where
    findKeySub :: Sub msg -> Maybe (KeyEvent -> Maybe msg)
    findKeySub SubNone = Nothing
    findKeySub (SubKey f) = Just f
    findKeySub (SubBatch subs) = 
      foldr (\s acc -> case findKeySub s of { Just f -> Just f; Nothing -> acc }) Nothing subs
    findKeySub _ = Nothing

-- | Send multiple key events
sendKeys :: TestModel model msg -> [KeyEvent] -> IO ()
sendKeys tm = mapM_ (sendKey tm)

-- | Send a mouse event
sendMouse :: TestModel model msg -> MouseEvent -> IO ()
sendMouse TestModel{..} me = do
  model <- readTVarIO tmModelVar
  case findMouseSub (tmSubsF model) of
    Just handler -> case handler me of
      Just msg -> do
        let (newModel, cmd) = tmUpdateF msg model
        atomically $ writeTVar tmModelVar newModel
        let output = tmViewF newModel
        atomically $ modifyTVar tmOutputVar (++ [output])
        case cmd of
          CmdQuit -> atomically $ writeTVar tmDoneVar True
          _ -> pure ()
      Nothing -> pure ()
    Nothing -> pure ()
  where
    findMouseSub :: Sub msg -> Maybe (MouseEvent -> Maybe msg)
    findMouseSub SubNone = Nothing
    findMouseSub (SubMouse f) = Just f
    findMouseSub (SubBatch subs) = 
      foldr (\s acc -> case findMouseSub s of { Just f -> Just f; Nothing -> acc }) Nothing subs
    findMouseSub _ = Nothing

-- | Send text as a sequence of key events
sendText :: TestModel model msg -> Text -> IO ()
sendText tm txt = forM_ (T.unpack txt) $ \c ->
  sendKey tm (KeyEvent (KeyChar c) noMod)

-- | Send a line of text followed by Enter
sendLine :: TestModel model msg -> Text -> IO ()
sendLine tm txt = do
  sendText tm txt
  sendKey tm (KeyEvent KeyEnter noMod)

-- | Send raw bytes (parsed as input)
sendBytes :: TestModel model msg -> ByteString -> IO ()
sendBytes tm bs = do
  let event = parseInput bs
  case event of
    InputKey ke -> sendKey tm ke
    InputMouse me -> sendMouse tm me
    _ -> pure ()

-- * Getting State

-- | Get the current model
getModel :: TestModel model msg -> IO model
getModel TestModel{..} = readTVarIO tmModelVar

-- | Get the most recent output
getOutput :: TestModel model msg -> IO ByteString
getOutput TestModel{..} = do
  outputs <- readTVarIO tmOutputVar
  pure $ if null outputs then "" else last outputs

-- | Get the output split into lines
getOutputLines :: TestModel model msg -> IO [ByteString]
getOutputLines tm = do
  output <- getOutput tm
  pure $ BS8.lines output

-- | Get all outputs (render history)
getAllOutput :: TestModel model msg -> IO [ByteString]
getAllOutput TestModel{..} = readTVarIO tmOutputVar

-- | Wait for output to contain a specific string (with timeout)
waitForOutput
  :: Int                      -- ^ Timeout in milliseconds
  -> ByteString               -- ^ Text to wait for
  -> TestModel model msg
  -> IO Bool
waitForOutput timeoutMs needle tm = go timeoutMs
  where
    go remaining
      | remaining <= 0 = pure False
      | otherwise = do
          output <- getOutput tm
          if BS.isInfixOf needle output
            then pure True
            else do
              threadDelay 10000  -- 10ms
              go (remaining - 10)

-- | Wait for model to satisfy a predicate
waitForModel
  :: Int                      -- ^ Timeout in milliseconds
  -> (model -> Bool)          -- ^ Predicate
  -> TestModel model msg
  -> IO Bool
waitForModel timeoutMs predicate tm = go timeoutMs
  where
    go remaining
      | remaining <= 0 = pure False
      | otherwise = do
          model <- getModel tm
          if predicate model
            then pure True
            else do
              threadDelay 10000  -- 10ms
              go (remaining - 10)

-- * Program Control

-- | Wait for the program to finish and return final model
--
-- @GoRef x/exp/teatest/teatest.go:TestModel.FinalModel
finalModel :: TestModel model msg -> IO model
finalModel = getModel

-- | Get the final output (last rendered frame)
finalOutput :: TestModel model msg -> IO ByteString
finalOutput = getOutput

-- | Check if the program is still running
isRunning :: TestModel model msg -> IO Bool
isRunning TestModel{..} = do
  done <- readTVarIO tmDoneVar
  pure (not done)

-- | Check if the program has finished
isDone :: TestModel model msg -> IO Bool
isDone TestModel{..} = readTVarIO tmDoneVar

-- * Pure Testing Utilities

-- | Run update function on a sequence of messages (pure)
--
-- @GoRef x/exp/teatest/teatest.go:RunTestModel (pure version)
runPure
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> [msg]
  -> model
runPure initF updateF msgs = fst $ runPureWithCmds initF updateF msgs

-- | Run N messages and return the model
runPureN
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> Int
  -> msg
  -> model
runPureN initF updateF n msg = runPure initF updateF (replicate n msg)

-- | Run update function and collect all intermediate (model, cmd) pairs
runPureWithCmds
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> [msg]
  -> (model, [Cmd msg])
runPureWithCmds (initModel, initCmd) updateF msgs =
  foldl step (initModel, [initCmd]) msgs
  where
    step (model, cmds) msg =
      let (newModel, cmd) = updateF msg model
      in (newModel, cmds ++ [cmd])

-- | Collect all view outputs for a sequence of messages
collectOutputs
  :: (model, Cmd msg)
  -> (msg -> model -> (model, Cmd msg))
  -> (model -> ByteString)
  -> [msg]
  -> [ByteString]
collectOutputs (initModel, _) updateF viewF msgs =
  viewF initModel : go initModel msgs
  where
    go _ [] = []
    go model (m:ms) =
      let (newModel, _) = updateF m model
      in viewF newModel : go newModel ms

-- * Golden Testing

-- | Compare output against a golden file, creating it if it doesn't exist
--
-- @GoRef x/exp/teatest/teatest.go:TestModel.Golden
goldenOutput
  :: FilePath
  -> TestModel model msg
  -> IO (Either String ())
goldenOutput path tm = do
  output <- getOutput tm
  goldenCompare path output

-- | Compare a ByteString against a golden file
goldenCompare
  :: FilePath
  -> ByteString
  -> IO (Either String ())
goldenCompare path actual = do
  exists <- doesFileExist path
  if exists
    then do
      expected <- BS.readFile path
      if expected == actual
        then pure (Right ())
        else pure $ Left $ "Golden mismatch:\n" ++
             "Expected:\n" ++ BS8.unpack expected ++
             "\nActual:\n" ++ BS8.unpack actual
    else do
      -- Create the golden file
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path actual
      pure (Right ())

-- | Assert that output contains a specific string
assertOutputContains :: ByteString -> TestModel model msg -> IO Bool
assertOutputContains needle tm = do
  output <- getOutput tm
  pure $ BS.isInfixOf needle output

-- | Assert that output matches a predicate
assertOutputMatches :: (ByteString -> Bool) -> TestModel model msg -> IO Bool
assertOutputMatches predicate tm = do
  output <- getOutput tm
  pure $ predicate output

-- * Input Generation (for Hedgehog property testing)

-- | Generate a random key
genKey :: Gen Key
genKey = Gen.choice
  [ genPrintableChar
  , genControlKey
  , genArrowKey
  , genFunctionKey
  ]

-- | Generate a full key event
genKeyEvent :: Gen KeyEvent
genKeyEvent = KeyEvent <$> genKey <*> genKeyMod

-- | Generate a key modifier
genKeyMod :: Gen KeyMod
genKeyMod = KeyMod
  <$> Gen.bool  -- shift
  <*> Gen.bool  -- alt
  <*> Gen.bool  -- ctrl

-- | Generate a printable character key
genPrintableChar :: Gen Key
genPrintableChar = KeyChar <$> Gen.alphaNum

-- | Generate a control key
genControlKey :: Gen Key
genControlKey = Gen.element
  [ KeyEnter
  , KeyBackspace
  , KeyDelete
  , KeyTab
  , KeyEscape
  , KeySpace
  , KeyHome
  , KeyEnd
  , KeyPageUp
  , KeyPageDown
  , KeyInsert
  ]

-- | Generate an arrow key
genArrowKey :: Gen Key
genArrowKey = Gen.element [KeyUp, KeyDown, KeyLeft, KeyRight]

-- | Generate a function key (F1-F12)
genFunctionKey :: Gen Key
genFunctionKey = KeyF <$> Gen.int (Range.linear 1 12)


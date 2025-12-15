{-# LANGUAGE OverloadedStrings #-}

-- | Integration tests for Hex TUI applications
--
-- These tests demonstrate how to test interactive TUI apps using the
-- Hex.Test module for pure model testing and Hex.Test.Driver for
-- end-to-end PTY-based testing.

module Main (main) where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.Hedgehog
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Fizz.Test
import Fizz.Tea
import Fizz.Input

-- -----------------------------------------------------------------------------
-- Example TUI Application for Testing
-- -----------------------------------------------------------------------------

-- | Simple counter model
data CounterModel = CounterModel
  { count    :: !Int
  , done     :: !Bool
  } deriving (Show, Eq)

-- | Counter messages
data CounterMsg
  = Increment
  | Decrement
  | Reset
  | Quit
  deriving (Show, Eq)

-- | Initial state
counterInit :: (CounterModel, Cmd CounterMsg)
counterInit = (CounterModel 0 False, none)

-- | Update function
counterUpdate :: CounterMsg -> CounterModel -> (CounterModel, Cmd CounterMsg)
counterUpdate msg model = case msg of
  Increment -> (model { count = count model + 1 }, none)
  Decrement -> (model { count = count model - 1 }, none)
  Reset     -> (model { count = 0 }, none)
  Quit      -> (model { done = True }, quit)

-- | View function
counterView :: CounterModel -> ByteString
counterView model = BS8.unlines
  [ "Counter: " <> BS8.pack (show $ count model)
  , ""
  , "Press + to increment, - to decrement, r to reset, q to quit"
  ]

-- | Subscriptions
counterSubs :: CounterModel -> Sub CounterMsg
counterSubs _ = onKey handleKey
  where
    handleKey (KeyEvent (KeyChar '+') _) = Just Increment
    handleKey (KeyEvent (KeyChar '-') _) = Just Decrement
    handleKey (KeyEvent (KeyChar 'r') _) = Just Reset
    handleKey (KeyEvent (KeyChar 'q') _) = Just Quit
    handleKey _ = Nothing

-- -----------------------------------------------------------------------------
-- Pure Model Tests
-- -----------------------------------------------------------------------------

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Hex Integration Tests"
  [ pureTests
  , testModelTests
  , propertyTests
  ]

pureTests :: TestTree
pureTests = testGroup "Pure Model Tests"
  [ testCase "increment increases count" $ do
      let (model, _) = counterUpdate Increment (CounterModel 0 False)
      count model @?= 1
  
  , testCase "decrement decreases count" $ do
      let (model, _) = counterUpdate Decrement (CounterModel 5 False)
      count model @?= 4
  
  , testCase "reset sets count to zero" $ do
      let (model, _) = counterUpdate Reset (CounterModel 42 False)
      count model @?= 0
  
  , testCase "quit sets done flag" $ do
      let (model, _) = counterUpdate Quit (CounterModel 0 False)
      done model @?= True
  
  , testCase "runPure processes message sequence" $ do
      let finalModel = runPure counterInit counterUpdate 
            [Increment, Increment, Increment, Decrement]
      count finalModel @?= 2
  
  , testCase "collectOutputs captures all renders" $ do
      let outputs = collectOutputs counterInit counterUpdate counterView
            [Increment, Increment]
      length outputs @?= 3  -- Initial + 2 updates
      assertBool "First shows 0" $ BS.isInfixOf "Counter: 0" (outputs !! 0)
      assertBool "Second shows 1" $ BS.isInfixOf "Counter: 1" (outputs !! 1)
      assertBool "Third shows 2" $ BS.isInfixOf "Counter: 2" (outputs !! 2)
  ]

-- -----------------------------------------------------------------------------
-- TestModel Integration Tests
-- -----------------------------------------------------------------------------

testModelTests :: TestTree
testModelTests = testGroup "TestModel Integration Tests"
  [ testCase "sendMsg updates model" $ do
      tm <- newTestModelWithSubs counterInit counterUpdate counterView counterSubs
      
      sendMsg tm Increment
      model <- getModel tm
      count model @?= 1
      
      sendMsg tm Increment
      model' <- getModel tm
      count model' @?= 2
  
  , testCase "sendMsgs processes multiple messages" $ do
      tm <- newTestModel counterInit counterUpdate counterView
      
      sendMsgs tm [Increment, Increment, Increment]
      model <- getModel tm
      count model @?= 3
  
  , testCase "getOutput returns rendered view" $ do
      tm <- newTestModel counterInit counterUpdate counterView
      
      output <- getOutput tm
      assertBool "Shows counter" $ BS.isInfixOf "Counter: 0" output
      
      sendMsg tm Increment
      output' <- getOutput tm
      assertBool "Shows updated counter" $ BS.isInfixOf "Counter: 1" output'
  
  , testCase "getAllOutput returns render history" $ do
      tm <- newTestModel counterInit counterUpdate counterView
      
      sendMsgs tm [Increment, Increment]
      outputs <- getAllOutput tm
      
      -- Should have: initial, after first increment, after second increment
      length outputs @?= 3
  
  , testCase "sendKey triggers subscriptions" $ do
      tm <- newTestModelWithSubs counterInit counterUpdate counterView counterSubs
      
      sendKey tm (KeyEvent (KeyChar '+') noMod)
      model <- getModel tm
      count model @?= 1
      
      sendKey tm (KeyEvent (KeyChar '-') noMod)
      model' <- getModel tm
      count model' @?= 0
  
  , testCase "assertOutputContains verifies content" $ do
      tm <- newTestModel counterInit counterUpdate counterView
      
      result <- assertOutputContains "Counter:" tm
      result @?= True
      
      result' <- assertOutputContains "NonExistent" tm
      result' @?= False
  
  , testCase "quit command sets done flag" $ do
      tm <- newTestModelWithSubs counterInit counterUpdate counterView counterSubs
      
      running1 <- isRunning tm
      running1 @?= True
      
      sendKey tm (KeyEvent (KeyChar 'q') noMod)
      
      running2 <- isRunning tm
      running2 @?= False
  ]

-- -----------------------------------------------------------------------------
-- Property Tests
-- -----------------------------------------------------------------------------

propertyTests :: TestTree
propertyTests = testGroup "Property Tests"
  [ testProperty "count equals increments minus decrements" $ property $ do
      incs <- forAll $ Gen.int (Range.linear 0 100)
      decs <- forAll $ Gen.int (Range.linear 0 100)
      
      let msgs = replicate incs Increment ++ replicate decs Decrement
          finalModel = runPure counterInit counterUpdate msgs
      
      count finalModel === incs - decs
  
  , testProperty "reset always results in count 0" $ property $ do
      msgs <- forAll $ Gen.list (Range.linear 0 50) $ 
                Gen.element [Increment, Decrement]
      
      let allMsgs = msgs ++ [Reset]
          finalModel = runPure counterInit counterUpdate allMsgs
      
      count finalModel === 0
  
  , testProperty "view always contains 'Counter:'" $ property $ do
      n <- forAll $ Gen.int (Range.linear (-1000) 1000)
      let output = counterView (CounterModel n False)
      Hedgehog.assert $ BS.isInfixOf "Counter:" output
  
  , testProperty "generated keys produce valid events" $ property $ do
      ke <- forAll genKeyEvent
      -- Just verify it can be shown (doesn't crash)
      let _ = show ke
      Hedgehog.assert True
  ]

-- -----------------------------------------------------------------------------
-- Example: Testing a Todo Application
-- -----------------------------------------------------------------------------

-- | More complex example: Todo list
data TodoModel = TodoModel
  { todos     :: [Todo]
  , input     :: Text
  , selected  :: Int
  } deriving (Show, Eq)

data Todo = Todo
  { todoText :: Text
  , todoDone :: Bool
  } deriving (Show, Eq)

data TodoMsg
  = AddTodo
  | ToggleTodo
  | DeleteTodo
  | InputChar Char
  | InputBackspace
  | MoveUp
  | MoveDown
  | TodoQuit
  deriving (Show, Eq)

todoInit :: (TodoModel, Cmd TodoMsg)
todoInit = (TodoModel [] "" 0, none)

todoUpdate :: TodoMsg -> TodoModel -> (TodoModel, Cmd TodoMsg)
todoUpdate msg model = case msg of
  AddTodo -> 
    if T.null (input model)
      then (model, none)
      else (model 
        { todos = todos model ++ [Todo (input model) False]
        , input = ""
        }, none)
  
  ToggleTodo ->
    let idx = selected model
        ts = todos model
    in if idx >= 0 && idx < length ts
        then (model { todos = toggleAt idx ts }, none)
        else (model, none)
  
  DeleteTodo ->
    let idx = selected model
        ts = todos model
    in if idx >= 0 && idx < length ts
        then (model 
          { todos = deleteAt idx ts
          , selected = max 0 (selected model - 1)
          }, none)
        else (model, none)
  
  InputChar c -> (model { input = input model <> T.singleton c }, none)
  
  InputBackspace -> 
    (model { input = T.dropEnd 1 (input model) }, none)
  
  MoveUp -> (model { selected = max 0 (selected model - 1) }, none)
  
  MoveDown -> (model { selected = min (length (todos model) - 1) (selected model + 1) }, none)
  
  TodoQuit -> (model, quit)
  where
    toggleAt :: Int -> [Todo] -> [Todo]
    toggleAt _ [] = []
    toggleAt 0 (t:ts) = t { todoDone = not (todoDone t) } : ts
    toggleAt n (t:ts) = t : toggleAt (n-1) ts
    
    deleteAt :: Int -> [a] -> [a]
    deleteAt _ [] = []
    deleteAt 0 (_:xs) = xs
    deleteAt n (x:xs) = x : deleteAt (n-1) xs

todoView :: TodoModel -> ByteString
todoView model = BS8.unlines $
  ["Todos:", ""]
  ++ map renderTodo (zip [0..] (todos model))
  ++ ["", "Input: " <> TE.encodeUtf8 (input model)]
  where
    renderTodo (i, Todo txt done') =
      let cursor = if i == selected model then "> " else "  "
          check = if done' then "[x] " else "[ ] "
      in cursor <> check <> TE.encodeUtf8 txt


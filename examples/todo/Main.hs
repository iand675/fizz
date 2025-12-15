{-# LANGUAGE OverloadedStrings #-}

-- | Todo Application
--
-- A complete todo list manager demonstrating Hex features:
-- - List navigation and selection
-- - Text input for adding items
-- - Filtering by status
-- - Styled UI
--
-- Run with: stack run example-todo

module Main (main) where

import Prelude hiding (reverse)

import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | A todo item
data TodoItem = TodoItem
  { todoText :: !T.Text
  , todoCompleted :: !Bool
  } deriving (Show, Eq)

-- | Filter mode
data FilterMode = All | Active | Completed
  deriving (Show, Eq)

-- | Application mode
data AppMode = Normal | Adding | Editing
  deriving (Show, Eq)

-- | Application state
data Model = Model
  { todos :: ![TodoItem]
  , cursor :: !Int
  , filterMode :: !FilterMode
  , appMode :: !AppMode
  , inputBuffer :: !T.Text
  , inputCursor :: !Int
  , shouldQuit :: !Bool
  }

-- | Initialize model with sample todos
initModel :: Model
initModel = Model
  { todos =
      [ TodoItem "Learn Haskell" True
      , TodoItem "Build a TUI with Hex" False
      , TodoItem "Write documentation" False
      , TodoItem "Add tests" False
      , TodoItem "Release to Hackage" False
      ]
  , cursor = 0
  , filterMode = All
  , appMode = Normal
  , inputBuffer = ""
  , inputCursor = 0
  , shouldQuit = False
  }

-- | Get filtered todos
filteredTodos :: Model -> [TodoItem]
filteredTodos model = case filterMode model of
  All -> todos model
  Active -> filter (not . todoCompleted) (todos model)
  Completed -> filter todoCompleted (todos model)

-- | Handle key events
handleKey :: KeyEvent -> Model -> Model
handleKey (KeyEvent key _mods) model = case appMode model of
  Normal -> handleNormalMode key model
  Adding -> handleInputMode key model True
  Editing -> handleInputMode key model False

handleNormalMode :: Key -> Model -> Model
handleNormalMode key model = case key of
  KeyChar 'q' -> model { shouldQuit = True }
  KeyEscape      -> model { shouldQuit = True }
  KeyUp       -> model { cursor = max 0 (cursor model - 1) }
  KeyDown     -> model { cursor = min (length (filteredTodos model) - 1) (cursor model + 1) }
  KeyChar 'k' -> model { cursor = max 0 (cursor model - 1) }
  KeyChar 'j' -> model { cursor = min (length (filteredTodos model) - 1) (cursor model + 1) }
  KeyChar ' ' -> toggleCurrent model
  KeyEnter    -> toggleCurrent model
  KeyChar 'a' -> model { appMode = Adding, inputBuffer = "", inputCursor = 0 }
  KeyChar 'e' -> startEditing model
  KeyChar 'd' -> deleteCurrent model
  KeyChar 'x' -> deleteCurrent model
  KeyChar 'c' -> clearCompleted model
  KeyChar '1' -> model { filterMode = All, cursor = 0 }
  KeyChar '2' -> model { filterMode = Active, cursor = 0 }
  KeyChar '3' -> model { filterMode = Completed, cursor = 0 }
  KeyTab      -> cycleFilter model
  _           -> model

handleInputMode :: Key -> Model -> Bool -> Model
handleInputMode key model isAdding = case key of
  KeyEscape -> model { appMode = Normal, inputBuffer = "" }
  KeyEnter -> 
    if T.null (T.strip (inputBuffer model))
    then model { appMode = Normal, inputBuffer = "" }
    else if isAdding
         then addTodo model
         else updateTodo model
  KeyChar c -> model 
    { inputBuffer = T.take (inputCursor model) (inputBuffer model) 
                 <> T.singleton c 
                 <> T.drop (inputCursor model) (inputBuffer model)
    , inputCursor = inputCursor model + 1 
    }
  KeyBackspace -> 
    if inputCursor model > 0
    then model 
      { inputBuffer = T.take (inputCursor model - 1) (inputBuffer model) 
                   <> T.drop (inputCursor model) (inputBuffer model)
      , inputCursor = inputCursor model - 1 
      }
    else model
  KeyLeft -> model { inputCursor = max 0 (inputCursor model - 1) }
  KeyRight -> model { inputCursor = min (T.length (inputBuffer model)) (inputCursor model + 1) }
  KeyHome -> model { inputCursor = 0 }
  KeyEnd -> model { inputCursor = T.length (inputBuffer model) }
  _ -> model

-- | Toggle completion of current todo
toggleCurrent :: Model -> Model
toggleCurrent model =
  let filtered = filteredTodos model
      cur = cursor model
  in if cur >= 0 && cur < length filtered
     then let item = filtered !! cur
              newItem = item { todoCompleted = not (todoCompleted item) }
              idx = findIndex item (todos model)
          in model { todos = replaceAt idx newItem (todos model) }
     else model

-- | Start editing current todo
startEditing :: Model -> Model
startEditing model =
  let filtered = filteredTodos model
      cur = cursor model
  in if cur >= 0 && cur < length filtered
     then let item = filtered !! cur
          in model { appMode = Editing
                   , inputBuffer = todoText item
                   , inputCursor = T.length (todoText item) 
                   }
     else model

-- | Update current todo with input buffer
updateTodo :: Model -> Model
updateTodo model =
  let filtered = filteredTodos model
      cur = cursor model
  in if cur >= 0 && cur < length filtered
     then let item = filtered !! cur
              newItem = item { todoText = T.strip (inputBuffer model) }
              idx = findIndex item (todos model)
          in model { todos = replaceAt idx newItem (todos model)
                   , appMode = Normal
                   , inputBuffer = "" 
                   }
     else model { appMode = Normal, inputBuffer = "" }

-- | Add new todo
addTodo :: Model -> Model
addTodo model = model
  { todos = todos model ++ [TodoItem (T.strip (inputBuffer model)) False]
  , appMode = Normal
  , inputBuffer = ""
  , cursor = length (todos model)
  }

-- | Delete current todo
deleteCurrent :: Model -> Model
deleteCurrent model =
  let filtered = filteredTodos model
      cur = cursor model
  in if cur >= 0 && cur < length filtered
     then let item = filtered !! cur
              idx = findIndex item (todos model)
          in model { todos = removeAt idx (todos model)
                   , cursor = max 0 (min (cursor model) (length (filteredTodos model) - 2))
                   }
     else model

-- | Clear all completed todos
clearCompleted :: Model -> Model
clearCompleted model = model 
  { todos = filter (not . todoCompleted) (todos model)
  , cursor = 0
  }

-- | Cycle through filter modes
cycleFilter :: Model -> Model
cycleFilter model = model 
  { filterMode = case filterMode model of
      All -> Active
      Active -> Completed
      Completed -> All
  , cursor = 0
  }

-- | Find index of item in list
findIndex :: Eq a => a -> [a] -> Int
findIndex x xs = go 0 xs
  where
    go _ [] = -1
    go n (y:ys) = if x == y then n else go (n + 1) ys

-- | Replace item at index
replaceAt :: Int -> a -> [a] -> [a]
replaceAt n x xs = take n xs ++ [x] ++ drop (n + 1) xs

-- | Remove item at index
removeAt :: Int -> [a] -> [a]
removeAt n xs = take n xs ++ drop (n + 1) xs

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground yellow

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground yellow <> padding 1 2

activeTabStyle :: Style
activeTabStyle = bold <> reverse

inactiveTabStyle :: Style
inactiveTabStyle = faint

selectedStyle :: Style
selectedStyle = bold <> foreground cyan

completedStyle :: Style
completedStyle = strikethrough <> faint

completedIcon :: Style
completedIcon = foreground green

pendingIcon :: Style
pendingIcon = faint

cursorStyle :: Style
cursorStyle = reverse

statsStyle :: Style
statsStyle = faint

helpStyle :: Style
helpStyle = faint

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
      [ render titleStyle "TODO LIST"
      , ""
      , filterTabs
      , ""
      , todoList
      , inputArea
      , ""
      , statsLine
      , ""
      , helpLine
      ]
    
    filterTabs = joinHorizontal posCenter
      [ tabStyle All "1:All"
      , "  "
      , tabStyle Active "2:Active"
      , "  "
      , tabStyle Completed "3:Completed"
      ]
    
    tabStyle f label = 
      let style = if filterMode model == f then activeTabStyle else inactiveTabStyle
      in render style (" " <> label <> " ")
    
    todoList = 
      let filtered = filteredTodos model
      in if null filtered
         then render faint "No todos to show"
         else joinVertical posLeft $ zipWith renderTodo [0..] filtered
    
    renderTodo :: Int -> TodoItem -> BS.ByteString
    renderTodo idx item =
      let isSelected = cursor model == idx
          marker = if isSelected then render selectedStyle "▸ " else "  "
          icon = if todoCompleted item 
                 then render completedIcon "✓ " 
                 else render pendingIcon "○ "
          textStyle = if isSelected then selectedStyle 
                      else if todoCompleted item then completedStyle 
                      else emptyStyle
          text = render textStyle (TE.encodeUtf8 $ T.take 45 (todoText item))
      in marker <> icon <> text
    
    inputArea = case appMode model of
      Normal -> ""
      Adding -> "\n" <> renderInput "New todo: "
      Editing -> "\n" <> renderInput "Edit: "
    
    renderInput :: BS.ByteString -> BS.ByteString
    renderInput prompt =
      let buf = inputBuffer model
          cur = inputCursor model
          before = TE.encodeUtf8 $ T.take cur buf
          cursorChar = if cur < T.length buf 
                       then T.singleton (T.index buf cur) 
                       else " "
          after = TE.encodeUtf8 $ T.drop (cur + 1) buf
      in prompt <> before <> render cursorStyle (TE.encodeUtf8 cursorChar) <> after
    
    statsLine = render statsStyle $
      BS8.pack (show (length (filter todoCompleted (todos model)))) <>
      "/" <>
      BS8.pack (show (length (todos model))) <>
      " completed"
    
    helpLine = case appMode model of
      Normal -> render helpStyle "a:Add  e:Edit  d:Delete  Space:Toggle  c:Clear  q:Quit"
      _ -> render helpStyle "Enter:Confirm  Esc:Cancel"

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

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

runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== TODO DEMO (Non-interactive) ==="
  putStrLn ""
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (view model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      c <- BS.hGetSome stdin 32
      let event = parseInput c
      case event of
        InputKey ke -> runLoop (handleKey ke model)
        _ -> runLoop model

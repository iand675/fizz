{-# LANGUAGE OverloadedStrings #-}

-- | Sequence Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/sequence
--
-- Demonstrates sequential command execution.
-- Shows a pipeline of steps that execute one after another.
--
-- Controls:
-- - Enter: Start sequence
-- - r: Reset and restart
-- - q/Esc: Quit
--
-- Run with: stack run example-sequence

module Main (main) where

import Control.Concurrent (threadDelay, forkIO, MVar, newEmptyMVar, putMVar, tryTakeMVar)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Step status
data StepStatus = Pending | Running | Complete | Failed
  deriving (Show, Eq)

-- | Pipeline step
data Step = Step
  { stepName :: !String
  , stepDuration :: !Int  -- milliseconds
  , stepStatus :: !StepStatus
  , stepProgress :: !Float
  } deriving (Show)

-- | Initial steps
initialSteps :: [Step]
initialSteps =
  [ Step "Downloading dependencies" 1500 Pending 0.0
  , Step "Compiling source code" 2000 Pending 0.0
  , Step "Running tests" 1800 Pending 0.0
  , Step "Building artifacts" 1200 Pending 0.0
  , Step "Deploying to staging" 1000 Pending 0.0
  ]

-- | Application state
data Model = Model
  { steps :: ![Step]
  , currentStep :: !Int
  , started :: !Bool
  , allComplete :: !Bool
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = Start
  | Tick
  | StepComplete Int
  | Reset
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { steps = initialSteps
  , currentStep = 0
  , started = False
  , allComplete = False
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  Start
    | started model -> model
    | otherwise -> 
        let newSteps = zipWith (\i s -> if i == 0 then s { stepStatus = Running } else s) [0..] (steps model)
        in model { steps = newSteps, started = True }
  
  Tick
    | not (started model) -> model
    | allComplete model -> model
    | otherwise ->
        let updateStep i step
              | i /= currentStep model = step
              | stepStatus step /= Running = step
              | stepProgress step >= 1.0 = step { stepStatus = Complete, stepProgress = 1.0 }
              | otherwise = step { stepProgress = stepProgress step + 0.05 }
            newSteps = zipWith updateStep [0..] (steps model)
            currentDone = stepStatus (newSteps !! currentStep model) == Complete
            nextStep = currentStep model + 1
        in if currentDone && nextStep < length newSteps
           then model 
             { steps = zipWith (\i s -> if i == nextStep then s { stepStatus = Running } else s) [0..] newSteps
             , currentStep = nextStep
             }
           else if currentDone && nextStep >= length newSteps
                then model { steps = newSteps, allComplete = True }
                else model { steps = newSteps }
  
  StepComplete _ -> model
  
  Reset -> initModel
  
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyEnter    -> Start
  KeyChar 'r' -> Reset
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Spinner frames
spinnerFrames :: [BS.ByteString]
spinnerFrames = map Seq.utf8 ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground cyan

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

pendingIcon :: Style
pendingIcon = faint

runningIcon :: Style
runningIcon = foreground yellow

completeIcon :: Style
completeIcon = foreground green

failedIcon :: Style
failedIcon = foreground red

pendingBar :: Style
pendingBar = faint

runningBar :: Style
runningBar = foreground yellow

completeBar :: Style
completeBar = foreground green

failedBar :: Style
failedBar = foreground red

statusRunning :: Style
statusRunning = foreground yellow

statusComplete :: Style
statusComplete = bold <> foreground green

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> Int -> BS.ByteString
view model frame = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "SEQUENTIAL PIPELINE"
      , ""
      , stepsList
      , ""
      , statusLine
      , ""
      , render dimStyle "Enter: Start • r: Reset • q: Quit"
      ]
    
    stepsList = joinVertical posLeft $ zipWith (renderStep frame) [0..] (steps model)
    
    renderStep :: Int -> Int -> Step -> BS.ByteString
    renderStep f idx step =
      let icon = case stepStatus step of
            Pending  -> render pendingIcon "○"
            Running  -> render runningIcon (spinnerFrames !! (f `mod` length spinnerFrames))
            Complete -> render completeIcon "✓"
            Failed   -> render failedIcon "✗"
          
          name = BS8.pack $ take 28 (stepName step ++ replicate 28 ' ')
          
          bar = case stepStatus step of
            Pending  -> render pendingBar (BS8.pack $ replicate 20 '░')
            Running  -> 
              let filled = round (stepProgress step * 20)
                  empty = 20 - filled
              in render runningBar (BS8.pack $ replicate filled '█') <>
                 render pendingBar (BS8.pack $ replicate empty '░')
            Complete -> render completeBar (BS8.pack $ replicate 20 '█')
            Failed   -> render failedBar (BS8.pack $ replicate 20 '█')
      in icon <> " " <> name <> " " <> bar
    
    statusLine
      | allComplete model = render statusComplete "✓ All steps completed successfully!"
      | started model = render statusRunning ("Step " <> BS8.pack (show (currentStep model + 1)) <>
                                              " of " <> BS8.pack (show (length (steps model))) <> " running...")
      | otherwise = render dimStyle "Press Enter to start the pipeline..."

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
  
  runLoop initModel 0
  
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

-- | Run in non-interactive mode
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== SEQUENCE DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "Initial state:"
  BS.hPut stdout (view initModel 0)
  hFlush stdout
  putStrLn ""
  putStrLn "Running state:"
  let runningModel = initModel 
        { started = True
        , currentStep = 2
        , steps = zipWith setStatus [0..] initialSteps
        }
      setStatus i s
        | i < 2 = s { stepStatus = Complete, stepProgress = 1.0 }
        | i == 2 = s { stepStatus = Running, stepProgress = 0.6 }
        | otherwise = s
  BS.hPut stdout (view runningModel 3)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> Int -> IO ()
runLoop model frame = do
  BS.hPut stdout (view model frame)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else do
      hasInput <- hReady stdin
      model' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> return (update (handleKey ke) model)
            _ -> return model
        else return model
      
      -- Tick for animation
      threadDelay 50000
      runLoop (update Tick model') (frame + 1)

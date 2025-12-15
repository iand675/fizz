{-# LANGUAGE OverloadedStrings #-}

-- | Package Manager Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/package-manager
--
-- Demonstrates multiple concurrent progress bars simulating
-- package downloads.
--
-- Controls:
-- - q/Esc: Quit
--
-- Run with: stack run example-package-manager

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)
import System.Random (randomRIO)
import Text.Printf (printf)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Package information
data Package = Package
  { pkgName :: !String
  , pkgVersion :: !String
  , pkgSize :: !Int       -- in KB
  , pkgProgress :: !Float -- 0.0 to 1.0
  , pkgSpeed :: !Float    -- download speed multiplier
  , pkgComplete :: !Bool
  } deriving (Show)

-- | Initial packages
initialPackages :: [Package]
initialPackages =
  [ Package "react" "18.2.0" 2500 0.0 1.2 False
  , Package "typescript" "5.0.4" 8200 0.0 0.8 False
  , Package "webpack" "5.88.0" 4100 0.0 1.5 False
  , Package "eslint" "8.45.0" 3300 0.0 0.9 False
  , Package "prettier" "3.0.0" 1800 0.0 2.0 False
  , Package "lodash" "4.17.21" 1400 0.0 1.8 False
  ]

-- | Application state
data Model = Model
  { packages :: ![Package]
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = Tick
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { packages = initialPackages
  , shouldQuit = False
  }

-- | Update function
update :: Float -> Msg -> Model -> Model
update delta msg model = case msg of
  Tick ->
    let updatePkg pkg
          | pkgComplete pkg = pkg
          | pkgProgress pkg >= 1.0 = pkg { pkgProgress = 1.0, pkgComplete = True }
          | otherwise = pkg { pkgProgress = min 1.0 (pkgProgress pkg + delta * pkgSpeed pkg) }
    in model { packages = map updatePkg (packages model) }
  Quit -> model { shouldQuit = True }
  NoOp -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground green

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground green <> padding 1 2

progressBarStyle :: Style
progressBarStyle = foreground green

progressEmptyStyle :: Style
progressEmptyStyle = faint

versionStyle :: Style
versionStyle = faint

completeIcon :: Style
completeIcon = foreground green

pendingIcon :: Style
pendingIcon = foreground yellow

summaryCompleteStyle :: Style
summaryCompleteStyle = bold <> foreground green

summaryProgressStyle :: Style
summaryProgressStyle = foreground yellow

dimStyle :: Style
dimStyle = faint

-- | Progress bar
renderProgressBar :: Float -> Int -> BS.ByteString
renderProgressBar progress barWidth =
  let filled = round (progress * fromIntegral barWidth)
      empty = barWidth - filled
  in render progressBarStyle (BS8.pack $ replicate filled '█') <>
     render progressEmptyStyle (BS8.pack $ replicate empty '░')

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
      [ render titleStyle "PACKAGE MANAGER"
      , ""
      , "Installing packages..."
      , ""
      , packageList
      , ""
      , summaryLine
      , ""
      , render dimStyle "q: Quit"
      ]
    
    packageList = joinVertical posLeft $ map renderPackage (packages model)
    
    renderPackage :: Package -> BS.ByteString
    renderPackage pkg =
      let icon = if pkgComplete pkg 
                 then render completeIcon "✓"
                 else render pendingIcon "◦"
          name = BS8.pack $ take 15 (pkgName pkg ++ replicate 15 ' ')
          version = render versionStyle (BS8.pack $ take 8 (pkgVersion pkg ++ replicate 8 ' '))
          bar = renderProgressBar (pkgProgress pkg) 20
          pct = BS8.pack $ printf "%5.1f%%" (pkgProgress pkg * 100)
          size = BS8.pack $ printf "%4dKB" (pkgSize pkg)
      in icon <> " " <> name <> " " <> version <> " " <> bar <> " " <> pct <> " " <> size
    
    total = length (packages model)
    completed = length $ filter pkgComplete (packages model)
    allComplete = completed == total
    
    summaryLine = 
      if allComplete 
      then render summaryCompleteStyle "✓ All packages installed!"
      else render summaryProgressStyle (BS8.pack $ show completed ++ "/" ++ show total ++ " packages complete")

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
  putStrLn "=== PACKAGE MANAGER DEMO (Non-interactive) ==="
  putStrLn ""
  -- Show initial state
  putStrLn "Initial state (0% progress):"
  BS.hPut stdout (view initModel)
  hFlush stdout
  putStrLn ""
  -- Show partially complete state
  putStrLn "Mid-download state:"
  let midModel = initModel 
        { packages = zipWith setProgress initialPackages [0.3, 0.5, 0.2, 0.8, 1.0, 0.6]
        }
  BS.hPut stdout (view midModel)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"
  where
    setProgress pkg prog = pkg { pkgProgress = prog, pkgComplete = prog >= 1.0 }

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  BS.hPut stdout (view model)
  hFlush stdout
  
  if shouldQuit model
    then return ()
    else do
      hasInput <- hReady stdin
      model' <- if hasInput
        then do
          c <- BS.hGetSome stdin 32
          case parseInput c of
            InputKey ke -> return (update 0 (handleKey ke) model)
            _ -> return model
        else return model
      
      -- Random speed variation for realism
      delta <- randomRIO (0.01, 0.03) :: IO Float
      
      -- Tick for progress
      threadDelay 50000
      runLoop (update delta Tick model')

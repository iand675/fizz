{-# LANGUAGE OverloadedStrings #-}

-- | Tabs Example
--
-- @GoRef: github.com/charmbracelet/bubbletea/examples/tabs
--
-- Demonstrates a tabbed interface with keyboard navigation.
-- Uses left/right arrows or number keys to switch between tabs.
--
-- Controls:
-- - Left/Right arrows or h/l: Switch tabs
-- - 1-4: Jump to specific tab
-- - q/Esc: Quit
--
-- Run with: stack run example-tabs

module Main (main) where

import Control.Concurrent (threadDelay)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Tab data
data Tab = Tab
  { tabTitle :: !String
  , tabContent :: !String
  } deriving (Show)

-- | All available tabs
tabs :: [Tab]
tabs =
  [ Tab "Lip Gloss" lipGlossContent
  , Tab "Blush" blushContent
  , Tab "Eye Shadow" eyeShadowContent
  , Tab "Mascara" mascaraContent
  ]

lipGlossContent :: String
lipGlossContent = unlines
  [ "Lip gloss is a cosmetic product used to"
  , "give lips a glossy lustre and sometimes"
  , "subtle color. It is distributed as a"
  , "liquid or a soft solid (in the case of"
  , "stick-type lip gloss)."
  , ""
  , "Available in many different colors and"
  , "finishes, lip gloss has been popular"
  , "since the 1930s."
  ]

blushContent :: String
blushContent = unlines
  [ "Blush is a cosmetic typically used to"
  , "redden the cheeks to provide a youthful"
  , "appearance and to highlight the"
  , "cheekbones."
  , ""
  , "Blush is applied to the apples of the"
  , "cheeks and blended outward."
  ]

eyeShadowContent :: String
eyeShadowContent = unlines
  [ "Eye shadow is a cosmetic applied"
  , "primarily to the eyelids to enhance"
  , "one's appearance."
  , ""
  , "Eye shadow can add depth and dimension"
  , "to one's eyes, complement one's eye"
  , "color, make one's eyes appear larger,"
  , "or simply draw attention to the eyes."
  ]

mascaraContent :: String
mascaraContent = unlines
  [ "Mascara is a cosmetic commonly used to"
  , "enhance the eyelashes. It may darken,"
  , "thicken, lengthen, and/or define the"
  , "eyelashes."
  , ""
  , "Normally in one of three forms—liquid,"
  , "powder, or cream—the modern mascara"
  , "commonly has a wand applicator."
  ]

-- | Application state
data Model = Model
  { activeTab :: !Int
  , shouldQuit :: !Bool
  } deriving (Show)

-- | Messages
data Msg
  = NextTab
  | PrevTab
  | GoToTab Int
  | Quit
  | NoOp
  deriving (Show)

-- | Initial model
initModel :: Model
initModel = Model
  { activeTab = 0
  , shouldQuit = False
  }

-- | Update function
update :: Msg -> Model -> Model
update msg model = case msg of
  NextTab   -> model { activeTab = (activeTab model + 1) `mod` length tabs }
  PrevTab   -> model { activeTab = (activeTab model - 1) `mod` length tabs }
  GoToTab n -> model { activeTab = max 0 (min (length tabs - 1) n) }
  Quit      -> model { shouldQuit = True }
  NoOp      -> model

-- | Convert key events to messages
handleKey :: KeyEvent -> Msg
handleKey (KeyEvent key _mods) = case key of
  KeyRight    -> NextTab
  KeyLeft     -> PrevTab
  KeyChar 'l' -> NextTab
  KeyChar 'h' -> PrevTab
  KeyChar '1' -> GoToTab 0
  KeyChar '2' -> GoToTab 1
  KeyChar '3' -> GoToTab 2
  KeyChar '4' -> GoToTab 3
  KeyChar 'q' -> Quit
  KeyEscape   -> Quit
  _           -> NoOp

-- | Styles
activeTabStyle :: Style
activeTabStyle = bold <> foreground white <> background blue

inactiveTabStyle :: Style
inactiveTabStyle = faint

contentBoxStyle :: Style
contentBoxStyle = border normalBorder <> borderForeground cyan

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , "  "
  , tabBar
  , "\n"
  , "  "
  , BS8.pack (replicate 60 '─')
  , "\n"
  , "\n"
  , contentArea
  , "\n"
  , "\n"
  , "  "
  , render dimStyle "←/→ or h/l: Switch tabs • 1-4: Jump to tab • q: Quit"
  , "\n"
  ]
  where
    tabBar = BS.intercalate " " $ zipWith renderTab [0..] tabs
    
    renderTab :: Int -> Tab -> BS.ByteString
    renderTab idx tab =
      let style = if activeTab model == idx then activeTabStyle else inactiveTabStyle
      in render style (" " <> BS8.pack (tabTitle tab) <> " ")
    
    contentArea = render contentBoxStyle contentLines
    
    contentLines = joinVertical posLeft $ map BS8.pack $ 
      take 12 (lines (tabContent (tabs !! activeTab model)) ++ repeat "")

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
  putStrLn "=== TABS DEMO (Non-interactive) ==="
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
          case parseInput c of
            InputKey ke -> runLoop (update (handleKey ke) model)
            _ -> runLoop model
        else do
          threadDelay 16000
          runLoop model

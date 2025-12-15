{-# LANGUAGE OverloadedStrings #-}

-- | Layout Demo
--
-- Demonstrates the Hex.Style layout capabilities with horizontal and
-- vertical compositions, and border styles.
--
-- Run with: stack run example-layout

module Main (main) where

import qualified Data.ByteString as BS
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY
    then runInteractive
    else runNonInteractive

-- | Run in interactive mode (with TTY)
runInteractive :: IO ()
runInteractive = do
  -- Set up terminal
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  
  -- Enter alternate screen and hide cursor
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  
  -- Show the demo
  BS.hPut stdout viewLayout
  hFlush stdout
  
  -- Wait for quit
  waitForQuit
  
  -- Cleanup
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  
  putStrLn "Goodbye!"

-- | Run in non-interactive mode (no TTY)
runNonInteractive :: IO ()
runNonInteractive = do
  -- Just print the view and exit
  BS.hPut stdout viewLayout
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Wait for q or Esc
waitForQuit :: IO ()
waitForQuit = do
  c <- BS.hGetSome stdin 32
  case parseInput c of
    InputKey (KeyEvent (KeyChar 'q') _) -> return ()
    InputKey (KeyEvent KeyEscape _) -> return ()
    _ -> waitForQuit

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground cyan

sectionTitleStyle :: Style
sectionTitleStyle = bold <> underline

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground cyan <> padding 1 2

flex1Style :: Style
flex1Style = background blue <> foreground white <> padding 0 2

flex2Style :: Style
flex2Style = background magenta <> foreground white <> padding 0 2

flex3Style :: Style
flex3Style = background cyan <> foreground white <> padding 0 2

fixedStyle :: Style
fixedStyle = background red <> foreground white <> padding 0 1

flexibleStyle :: Style
flexibleStyle = background green <> foreground white <> padding 0 1

headerStyle :: Style
headerStyle = background yellow <> foreground black <> padding 0 1

bodyStyle :: Style
bodyStyle = background blue <> foreground white <> padding 0 1

footerStyle :: Style
footerStyle = background magenta <> foreground white <> padding 0 1

sidebarStyle :: Style
sidebarStyle = background white <> foreground black <> padding 0 1

panelAStyle :: Style
panelAStyle = background green <> foreground white <> padding 0 1

panelBStyle :: Style
panelBStyle = background yellow <> foreground black <> padding 0 1

panelCStyle :: Style
panelCStyle = background magenta <> foreground white <> padding 0 1

panelDStyle :: Style
panelDStyle = background cyan <> foreground white <> padding 0 1

leftAlignStyle :: Style
leftAlignStyle = foreground yellow

dimStyle :: Style
dimStyle = faint

-- | Render the layout showcase
viewLayout :: BS.ByteString
viewLayout = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , render boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "LAYOUT DEMO"
      , ""
      , render sectionTitleStyle "HORIZONTAL LAYOUT"
      , ""
      , horizontalDemo
      , ""
      , render sectionTitleStyle "FIXED + FLEXIBLE"
      , ""
      , fixedFlexDemo
      , ""
      , render sectionTitleStyle "VERTICAL LAYOUT"
      , ""
      , verticalDemo
      , ""
      , render sectionTitleStyle "ALIGNMENT"
      , ""
      , alignmentDemo
      , ""
      , render dimStyle "Press 'q' to quit"
      ]
    
    horizontalDemo = joinHorizontal posCenter
      [ render flex1Style " Flex 1 "
      , " "
      , render flex2Style " Flex 2 "
      , " "
      , render flex3Style " Flex 3 "
      ]
    
    fixedFlexDemo = joinHorizontal posCenter
      [ render fixedStyle " Fixed 10 "
      , " "
      , render flexibleStyle " Flexible (fills remaining) "
      ]
    
    verticalDemo = joinVertical posLeft
      [ render headerStyle "  Header  "
      , render bodyStyle "           "
      , render bodyStyle "   Body    "
      , render bodyStyle "  (flex)   "
      , render bodyStyle "           "
      , render footerStyle "  Footer   "
      ]
    
    alignmentDemo = joinHorizontal posCenter
      [ render (border normalBorder <> padding 0 1) $ render leftAlignStyle "Left aligned"
      , " "
      , render (border normalBorder <> padding 0 1) $ render leftAlignStyle "Center aligned"
      , " "
      , render (border normalBorder <> padding 0 1) $ render leftAlignStyle "Right aligned"
      ]

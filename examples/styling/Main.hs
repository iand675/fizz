{-# LANGUAGE OverloadedStrings #-}

-- | Styling Demo
--
-- Demonstrates the Hex.Style module with colors, borders,
-- padding, and text formatting.
--
-- Run with: stack run example-styling

module Main (main) where

import Prelude hiding (reverse)

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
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
  BS.hPut stdout viewStyling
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
  BS.hPut stdout viewStyling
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
titleStyle = bold <> foreground white

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground white <> padding 1 2

sectionStyle :: Style
sectionStyle = bold <> underline

-- Color block styles
blackBlock :: Style
blackBlock = foreground black

redBlock :: Style
redBlock = foreground red

greenBlock :: Style
greenBlock = foreground green

yellowBlock :: Style
yellowBlock = foreground yellow

blueBlock :: Style
blueBlock = foreground blue

magentaBlock :: Style
magentaBlock = foreground magenta

cyanBlock :: Style
cyanBlock = foreground cyan

whiteBlock :: Style
whiteBlock = foreground white

-- Bright variants
brightBlackBlock :: Style
brightBlackBlock = foreground (brightBlack)

brightRedBlock :: Style
brightRedBlock = foreground (brightRed)

brightGreenBlock :: Style
brightGreenBlock = foreground (brightGreen)

brightYellowBlock :: Style
brightYellowBlock = foreground (brightYellow)

brightBlueBlock :: Style
brightBlueBlock = foreground (brightBlue)

brightMagentaBlock :: Style
brightMagentaBlock = foreground (brightMagenta)

brightCyanBlock :: Style
brightCyanBlock = foreground (brightCyan)

brightWhiteBlock :: Style
brightWhiteBlock = foreground (brightWhite)

-- Background styles
redBg :: Style
redBg = background red

greenBg :: Style
greenBg = background green

yellowBg :: Style
yellowBg = background yellow

blueBg :: Style
blueBg = background blue

magentaBg :: Style
magentaBg = background magenta

cyanBg :: Style
cyanBg = background cyan

whiteBg :: Style
whiteBg = background white

dimStyle :: Style
dimStyle = faint

-- | Render the styling showcase
viewStyling :: BS.ByteString
viewStyling = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , renderBS boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "STYLING DEMO"
      , ""
      , render sectionStyle "FOREGROUND COLORS"
      , ""
      , foregroundColors
      , ""
      , render sectionStyle "BRIGHT COLORS"
      , ""
      , brightColors1
      , brightColors2
      , ""
      , render sectionStyle "BACKGROUND COLORS"
      , ""
      , backgroundColors
      , ""
      , render sectionStyle "TEXT STYLES"
      , ""
      , textStyles
      , ""
      , render sectionStyle "BORDER STYLES"
      , ""
      , borderStyles
      , ""
      , render sectionStyle "COMBINED STYLES"
      , ""
      , combinedStyles
      , ""
      , render dimStyle "Press 'q' to quit"
      ]
    
    foregroundColors = joinHorizontal posCenter
      [ render blackBlock "◆ Black  "
      , render redBlock "◆ Red    "
      , render greenBlock "◆ Green  "
      , render yellowBlock "◆ Yellow "
      , render blueBlock "◆ Blue   "
      , render magentaBlock "◆ Magenta"
      , render cyanBlock "◆ Cyan   "
      , render whiteBlock "◆ White  "
      ]
    
    brightColors1 = joinHorizontal posCenter
      [ render brightBlackBlock "◆ Bright Black  "
      , render brightRedBlock "◆ Bright Red    "
      , render brightGreenBlock "◆ Bright Green  "
      , render brightYellowBlock "◆ Bright Yellow "
      ]
    
    brightColors2 = joinHorizontal posCenter
      [ render brightBlueBlock "◆ Bright Blue   "
      , render brightMagentaBlock "◆ Bright Magenta"
      , render brightCyanBlock "◆ Bright Cyan   "
      , render brightWhiteBlock "◆ Bright White  "
      ]
    
    backgroundColors = joinHorizontal posCenter
      [ render redBg "   "
      , " "
      , render greenBg "   "
      , " "
      , render yellowBg "   "
      , " "
      , render blueBg "   "
      , " "
      , render magentaBg "   "
      , " "
      , render cyanBg "   "
      , " "
      , render whiteBg "   "
      ]
    
    textStyles = joinHorizontal posCenter
      [ render bold "Bold      "
      , render faint "Dim       "
      , render italic "Italic    "
      , render underline "Underline "
      , render blink "Blink     "
      , render reverse "Reverse   "
      , render strikethrough "Strike    "
      ]
    
    borderStyles = joinHorizontal posTop
      [ render (border normalBorder <> padding 0 1) "  Light  "
      , "  "
      , render (border doubleBorder <> padding 0 1) "  Double "
      , "  "
      , render (border roundedBorder <> padding 0 1) " Rounded "
      , "  "
      , render (border thickBorder <> padding 0 1) "  Heavy  "
      ]
    
    combinedStyles = joinHorizontal posCenter
      [ render (bold <> foreground red <> background blue) " Bold Red on Blue "
      , "  "
      , render (italic <> foreground green <> background black) " Italic Green on Black "
      , "  "
      , render (bold <> underline <> foreground yellow) " Bold Underline Yellow "
      ]

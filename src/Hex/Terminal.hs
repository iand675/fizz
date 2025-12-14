{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Terminal
-- Description : Terminal capability detection and control
-- License     : BSD-3-Clause
--
-- Terminal capability detection, size queries, and raw mode control.
-- Corresponds to terminal handling in bubbletea.

module Hex.Terminal
  ( -- * Terminal Info
    TerminalSize(..)
  , getTerminalSize
  , ColorProfile(..)
  , detectColorProfile

    -- * Raw Mode
  , withRawMode
  , enableRawMode
  , disableRawMode

    -- * Queries
  , isTTY
  ) where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import System.IO (Handle, stdin, stdout, hIsTerminalDevice)
import System.Posix.Terminal
import System.Posix.IO (stdInput)

-- | Terminal dimensions in columns and rows
data TerminalSize = TerminalSize
  { termWidth  :: !Int
  , termHeight :: !Int
  } deriving (Show, Eq)

-- | Color support profile
data ColorProfile
  = NoColor        -- ^ No color support
  | Ascii          -- ^ Basic ANSI colors (8 colors)
  | Ansi256        -- ^ 256-color support
  | TrueColor      -- ^ 24-bit true color support
  deriving (Show, Eq, Ord)

-- | Get terminal size. Returns Nothing if not a TTY.
getTerminalSize :: IO (Maybe TerminalSize)
getTerminalSize = do
  isTerm <- isTTY stdout
  if isTerm
    then do
      -- Use TIOCGWINSZ via termios
      -- For now, fall back to environment or default
      -- TODO: Proper ioctl implementation
      pure $ Just $ TerminalSize 80 24
    else pure Nothing

-- | Detect the color profile of the terminal
detectColorProfile :: IO ColorProfile
detectColorProfile = do
  isTerm <- isTTY stdout
  if not isTerm
    then pure NoColor
    else do
      -- Check COLORTERM for truecolor
      -- Check TERM for 256color
      -- TODO: Proper environment variable checking
      pure Ansi256

-- | Check if a handle is connected to a TTY
isTTY :: Handle -> IO Bool
isTTY = hIsTerminalDevice

-- | Run an IO action with the terminal in raw mode
withRawMode :: IO a -> IO a
withRawMode action = bracket enableRawMode (const disableRawMode) (const action)

-- | Enable raw mode on stdin
enableRawMode :: IO TerminalAttributes
enableRawMode = do
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode (withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput) KeyboardInterrupts) StartStopOutput
  setTerminalAttributes stdInput newAttrs Immediately
  pure oldAttrs

-- | Disable raw mode (restore cooked mode)
disableRawMode :: IO ()
disableRawMode = do
  attrs <- getTerminalAttributes stdInput
  let newAttrs = withMode (withMode (withMode (withMode attrs EnableEcho) ProcessInput) KeyboardInterrupts) StartStopOutput
  setTerminalAttributes stdInput newAttrs Immediately


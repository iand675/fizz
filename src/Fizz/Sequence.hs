{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Sequence
-- Description : ANSI escape sequence construction
-- License     : BSD-3-Clause
--
-- Low-level ANSI escape sequence building using strict ByteStrings.
-- This module corresponds to the sequence-building functionality
-- spread across lipgloss and bubbletea in the Go ecosystem.
--
-- All builders produce strict ByteStrings via 'bytestring-strict-builder'.
-- Sequences are written directly to handles when possible to minimize
-- intermediate allocations.

module Fizz.Sequence
  ( -- * Core Types
    Sequence
  , Builder

    -- * UTF-8 Encoding
  , utf8

    -- * CSI Sequences
  , csi
  , sgr

    -- * Cursor Movement
  , cursorUp
  , cursorDown
  , cursorForward
  , cursorBack
  , cursorPosition
  , cursorHome
  , cursorSave
  , cursorRestore

    -- * Screen Control
  , clearScreen
  , clearLine
  , clearToEndOfLine
  , clearToEndOfScreen

    -- * Mode Control
  , showCursor
  , hideCursor
  , enableAltScreen
  , disableAltScreen
  , enableMouseTracking
  , disableMouseTracking

    -- * Building
  , toByteString
  , hPutSequence
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import System.IO (Handle)

-- | An ANSI escape sequence, represented as a strict ByteString.
type Sequence = ByteString

-- | Builder for constructing sequences efficiently.
-- Note: We use the standard ByteString.Builder here and convert to strict
-- at the boundary. For very short sequences, direct construction may be faster.
type Builder = BSB.Builder

-- | Properly UTF-8 encode a string to ByteString.
--
-- IMPORTANT: OverloadedStrings with ByteString truncates Unicode characters
-- to their code point mod 256. Use this function for Unicode content.
--
-- @
-- -- BAD: "╔═══╗" becomes "TPPW" with OverloadedStrings + ByteString
-- badBorder :: ByteString
-- badBorder = "╔═══╗"
--
-- -- GOOD: Properly encodes to UTF-8
-- goodBorder :: ByteString
-- goodBorder = utf8 "╔═══╗"
-- @
utf8 :: String -> ByteString
utf8 = TE.encodeUtf8 . T.pack

-- | The ESC character (0x1B)
esc :: Word8
esc = 0x1B

-- | The CSI introducer: ESC [
csiIntro :: ByteString
csiIntro = BS.pack [esc, 0x5B]  -- ESC [

-- | Build a CSI (Control Sequence Introducer) sequence.
-- CSI sequences have the form: ESC [ <params> <final byte>
csi :: ByteString -> ByteString
csi params = csiIntro <> params

-- | Build an SGR (Select Graphic Rendition) sequence.
-- SGR sequences have the form: ESC [ <params> m
sgr :: ByteString -> ByteString
sgr params = csi (params <> "m")

-- | Move cursor up n lines
cursorUp :: Int -> Sequence
cursorUp n = csi (intToBS n <> "A")

-- | Move cursor down n lines
cursorDown :: Int -> Sequence
cursorDown n = csi (intToBS n <> "B")

-- | Move cursor forward n columns
cursorForward :: Int -> Sequence
cursorForward n = csi (intToBS n <> "C")

-- | Move cursor back n columns
cursorBack :: Int -> Sequence
cursorBack n = csi (intToBS n <> "D")

-- | Set cursor position (1-indexed)
cursorPosition :: Int -> Int -> Sequence
cursorPosition row col = csi (intToBS row <> ";" <> intToBS col <> "H")

-- | Move cursor to home position (1,1)
cursorHome :: Sequence
cursorHome = csi "H"

-- | Save cursor position
cursorSave :: Sequence
cursorSave = csi "s"

-- | Restore cursor position
cursorRestore :: Sequence
cursorRestore = csi "u"

-- | Clear entire screen
clearScreen :: Sequence
clearScreen = csi "2J"

-- | Clear entire line
clearLine :: Sequence
clearLine = csi "2K"

-- | Clear from cursor to end of line
clearToEndOfLine :: Sequence
clearToEndOfLine = csi "0K"

-- | Clear from cursor to end of screen
clearToEndOfScreen :: Sequence
clearToEndOfScreen = csi "0J"

-- | Show cursor
showCursor :: Sequence
showCursor = csi "?25h"

-- | Hide cursor
hideCursor :: Sequence
hideCursor = csi "?25l"

-- | Enable alternate screen buffer
enableAltScreen :: Sequence
enableAltScreen = csi "?1049h"

-- | Disable alternate screen buffer
disableAltScreen :: Sequence
disableAltScreen = csi "?1049l"

-- | Enable mouse tracking (SGR extended mode)
enableMouseTracking :: Sequence
enableMouseTracking = csi "?1000h" <> csi "?1006h"

-- | Disable mouse tracking
disableMouseTracking :: Sequence
disableMouseTracking = csi "?1000l" <> csi "?1006l"

-- | Convert builder to strict ByteString
toByteString :: Builder -> ByteString
toByteString = LBS.toStrict . BSB.toLazyByteString

-- | Write a sequence directly to a handle
hPutSequence :: Handle -> Sequence -> IO ()
hPutSequence h s = BS.hPut h s

-- | Convert Int to ByteString (ASCII digits)
intToBS :: Int -> ByteString
intToBS = LBS.toStrict . BSB.toLazyByteString . BSB.intDec


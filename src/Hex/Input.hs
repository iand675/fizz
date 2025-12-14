{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Input
-- Description : Terminal input event parsing
-- License     : BSD-3-Clause
--
-- Keyboard and mouse event parsing from terminal input.
-- Corresponds to input handling in bubbletea.

module Hex.Input
  ( -- * Key Events
    Key(..)
  , KeyMod(..)
  , KeyEvent(..)

    -- * Mouse Events
  , MouseEvent(..)
  , MouseButton(..)
  , MouseAction(..)

    -- * Input Events
  , InputEvent(..)

    -- * Parsing
  , parseInput
  , readKey
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word (Word8)
import System.IO (Handle, stdin, hSetBuffering, BufferMode(..))

-- | Keyboard key
data Key
  = KeyChar !Char
  | KeySpace
  | KeyEnter
  | KeyTab
  | KeyBackspace
  | KeyEscape
  | KeyUp
  | KeyDown
  | KeyLeft
  | KeyRight
  | KeyHome
  | KeyEnd
  | KeyPageUp
  | KeyPageDown
  | KeyInsert
  | KeyDelete
  | KeyF !Int  -- ^ Function key (1-12)
  | KeyUnknown !ByteString
  deriving (Show, Eq)

-- | Key modifiers
data KeyMod = KeyMod
  { modShift :: !Bool
  , modAlt   :: !Bool
  , modCtrl  :: !Bool
  } deriving (Show, Eq)

-- | No modifiers
noMod :: KeyMod
noMod = KeyMod False False False

-- | A keyboard event
data KeyEvent = KeyEvent
  { keyEventKey :: !Key
  , keyEventMod :: !KeyMod
  } deriving (Show, Eq)

-- | Mouse button
data MouseButton
  = MouseLeft
  | MouseMiddle
  | MouseRight
  | MouseWheelUp
  | MouseWheelDown
  | MouseNone
  deriving (Show, Eq)

-- | Mouse action type
data MouseAction
  = MousePress
  | MouseRelease
  | MouseMotion
  deriving (Show, Eq)

-- | A mouse event
data MouseEvent = MouseEvent
  { mouseButton :: !MouseButton
  , mouseAction :: !MouseAction
  , mouseX      :: !Int
  , mouseY      :: !Int
  , mouseMod    :: !KeyMod
  } deriving (Show, Eq)

-- | Result of parsing input
data InputEvent
  = InputKey !KeyEvent
  | InputMouse !MouseEvent
  | InputUnknown !ByteString
  | InputNone
  deriving (Show, Eq)

-- | Parse input bytes into an event
parseInput :: ByteString -> InputEvent
parseInput bs
  | BS.null bs = InputNone
  | BS.length bs == 1 = parseSingleByte (BS.head bs)
  | isEscapeSequence bs = parseEscapeSequence bs
  | otherwise = InputUnknown bs
  where
    isEscapeSequence s = BS.length s >= 2 && BS.head s == 0x1B

-- | Parse a single byte input
parseSingleByte :: Word8 -> InputEvent
parseSingleByte b = InputKey $ KeyEvent key noMod
  where
    key = case b of
      0x00 -> KeyChar '\0'  -- Ctrl+@
      0x01 -> KeyChar 'a'   -- Ctrl+A (with ctrl mod, handled separately)
      0x08 -> KeyBackspace
      0x09 -> KeyTab
      0x0D -> KeyEnter
      0x1B -> KeyEscape
      0x7F -> KeyBackspace
      _ | b >= 0x20 && b < 0x7F -> KeyChar (toEnum (fromIntegral b))
        | otherwise -> KeyUnknown (BS.singleton b)

-- | Parse an escape sequence
parseEscapeSequence :: ByteString -> InputEvent
parseEscapeSequence bs
  | BS.length bs < 2 = InputUnknown bs
  | otherwise = case BS.index bs 1 of
      0x5B -> parseCSI (BS.drop 2 bs)  -- ESC [
      0x4F -> parseSSI (BS.drop 2 bs)  -- ESC O (SS3)
      _    -> InputKey $ KeyEvent (KeyChar (toEnum (fromIntegral (BS.index bs 1)))) (noMod { modAlt = True })

-- | Parse CSI sequence (ESC [ ...)
parseCSI :: ByteString -> InputEvent
parseCSI bs
  | BS.null bs = InputUnknown (BS.pack [0x1B, 0x5B])
  | otherwise = case BS.last bs of
      0x41 -> InputKey $ KeyEvent KeyUp noMod      -- A
      0x42 -> InputKey $ KeyEvent KeyDown noMod    -- B
      0x43 -> InputKey $ KeyEvent KeyRight noMod   -- C
      0x44 -> InputKey $ KeyEvent KeyLeft noMod    -- D
      0x48 -> InputKey $ KeyEvent KeyHome noMod    -- H
      0x46 -> InputKey $ KeyEvent KeyEnd noMod     -- F
      _    -> InputUnknown (BS.pack [0x1B, 0x5B] <> bs)

-- | Parse SS3 sequence (ESC O ...)
parseSSI :: ByteString -> InputEvent
parseSSI bs
  | BS.null bs = InputUnknown (BS.pack [0x1B, 0x4F])
  | otherwise = case BS.head bs of
      0x50 -> InputKey $ KeyEvent (KeyF 1) noMod   -- P
      0x51 -> InputKey $ KeyEvent (KeyF 2) noMod   -- Q
      0x52 -> InputKey $ KeyEvent (KeyF 3) noMod   -- R
      0x53 -> InputKey $ KeyEvent (KeyF 4) noMod   -- S
      _    -> InputUnknown (BS.pack [0x1B, 0x4F] <> bs)

-- | Read a key event from stdin (blocking)
readKey :: IO (Maybe KeyEvent)
readKey = do
  bs <- BS.hGetSome stdin 32
  case parseInput bs of
    InputKey ke -> pure (Just ke)
    _           -> pure Nothing


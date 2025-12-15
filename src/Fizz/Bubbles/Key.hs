{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Key
-- Description : Keybinding management
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/key/key.go
--
-- A non-visual component for managing keybindings. Useful for
-- allowing users to remap keys and generating help views.

module Fizz.Bubbles.Key
  ( -- * Types
    Binding
  , BindingOpt

    -- * Construction
    -- | @GoRef bubbles/key/key.go:NewBinding
  , newBinding
  , withKeys
  , withHelp
  , withDisabled

    -- * Accessors
    -- | @GoRef bubbles/key/key.go:Binding.Keys
  , keys
    -- | @GoRef bubbles/key/key.go:Binding.Help
  , help
    -- | @GoRef bubbles/key/key.go:Binding.Enabled
  , enabled

    -- * Modification
    -- | @GoRef bubbles/key/key.go:Binding.SetEnabled
  , setEnabled
    -- | @GoRef bubbles/key/key.go:Binding.SetKeys
  , setKeys
    -- | @GoRef bubbles/key/key.go:Binding.SetHelp
  , setHelp

    -- * Matching
    -- | @GoRef bubbles/key/key.go:Matches
  , matches
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Fizz.Input (Key(..), KeyEvent(..))

-- | A keybinding with associated help text
--
-- @GoRef bubbles/key/key.go:Binding
data Binding = Binding
  { bindingKeys     :: ![Text]      -- ^ Keys that trigger this binding
  , bindingHelp     :: !(Text, Text) -- ^ (short key desc, action desc)
  , bindingEnabled  :: !Bool
  } deriving (Show, Eq)

-- | Option for constructing bindings
type BindingOpt = Binding -> Binding

-- | Create a new keybinding
newBinding :: [BindingOpt] -> Binding
newBinding opts = foldr ($) defaultBinding opts
  where
    defaultBinding = Binding
      { bindingKeys = []
      , bindingHelp = ("", "")
      , bindingEnabled = True
      }

-- | Set the keys for a binding
--
-- @GoRef bubbles/key/key.go:WithKeys
withKeys :: [Text] -> BindingOpt
withKeys ks b = b { bindingKeys = ks }

-- | Set help text for a binding
--
-- @GoRef bubbles/key/key.go:WithHelp
withHelp :: Text -> Text -> BindingOpt
withHelp keyDesc actionDesc b = b { bindingHelp = (keyDesc, actionDesc) }

-- | Create a disabled binding
--
-- @GoRef bubbles/key/key.go:WithDisabled
withDisabled :: BindingOpt
withDisabled b = b { bindingEnabled = False }

-- | Get the keys for a binding
keys :: Binding -> [Text]
keys = bindingKeys

-- | Get help text (key description, action description)
help :: Binding -> (Text, Text)
help = bindingHelp

-- | Check if binding is enabled
enabled :: Binding -> Bool
enabled = bindingEnabled

-- | Enable or disable a binding
setEnabled :: Bool -> Binding -> Binding
setEnabled e b = b { bindingEnabled = e }

-- | Set the keys
setKeys :: [Text] -> Binding -> Binding
setKeys ks b = b { bindingKeys = ks }

-- | Set help text
setHelp :: Text -> Text -> Binding -> Binding
setHelp k a b = b { bindingHelp = (k, a) }

-- | Check if a key event matches a binding
--
-- @GoRef bubbles/key/key.go:Matches
matches :: KeyEvent -> Binding -> Bool
matches (KeyEvent key _mods) binding
  | not (bindingEnabled binding) = False
  | otherwise = keyToText key `elem` bindingKeys binding

-- | Convert a Key to its text representation
keyToText :: Key -> Text
keyToText k = case k of
  KeyChar c   -> T.singleton c
  KeySpace    -> " "
  KeyEnter    -> "enter"
  KeyTab      -> "tab"
  KeyBackspace -> "backspace"
  KeyEscape   -> "esc"
  KeyUp       -> "up"
  KeyDown     -> "down"
  KeyLeft     -> "left"
  KeyRight    -> "right"
  KeyHome     -> "home"
  KeyEnd      -> "end"
  KeyPageUp   -> "pgup"
  KeyPageDown -> "pgdown"
  KeyInsert   -> "insert"
  KeyDelete   -> "delete"
  KeyF n      -> "f" <> T.pack (show n)
  KeyUnknown _ -> ""



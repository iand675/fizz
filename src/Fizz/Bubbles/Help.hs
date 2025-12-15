{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.Help
-- Description : Auto-generated keybinding help view
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/help/help.go
--
-- A customizable horizontal mini help view that automatically
-- generates itself from keybindings.

module Fizz.Bubbles.Help
  ( -- * Types
    Help
  , HelpMsg(..)
  , HelpStyle(..)
  , KeyMap(..)

    -- * Construction
    -- | @GoRef bubbles/help/help.go:New
  , newHelp
  , defaultStyle

    -- * Modification
    -- | @GoRef bubbles/help/help.go:SetWidth
  , setWidth
  , setStyle
  , setShowAll

    -- * Update
    -- | @GoRef bubbles/help/help.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/help/help.go:View
  , view
    -- | @GoRef bubbles/help/help.go:ShortHelpView
  , shortHelpView
    -- | @GoRef bubbles/help/help.go:FullHelpView
  , fullHelpView
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.List (transpose)

import Fizz.Bubbles.Key (Binding, help, enabled)
import Fizz.Style (Style, emptyStyle)

-- | Typeclass for types that provide keybindings
--
-- @GoRef bubbles/help/help.go:KeyMap
class KeyMap a where
  -- | Short help (single line)
  shortHelp :: a -> [Binding]
  -- | Full help (multiple columns)
  fullHelp :: a -> [[Binding]]

-- | Help style configuration
--
-- @GoRef bubbles/help/help.go:Styles
data HelpStyle = HelpStyle
  { styleEllipsis   :: !Style
  , styleKey        :: !Style
  , styleDesc       :: !Style
  , styleSeparator  :: !Style
  } deriving (Show, Eq)

-- | Default help style
defaultStyle :: HelpStyle
defaultStyle = HelpStyle
  { styleEllipsis = emptyStyle
  , styleKey = emptyStyle
  , styleDesc = emptyStyle
  , styleSeparator = emptyStyle
  }

-- | Help component state
--
-- @GoRef bubbles/help/help.go:Model
data Help = Help
  { helpWidth   :: !Int
  , helpShowAll :: !Bool
  , helpStyle   :: !HelpStyle
  } deriving (Show, Eq)

-- | Help messages
data HelpMsg
  = ToggleShowAll
  deriving (Show, Eq)

-- | Create a new help component
newHelp :: Help
newHelp = Help
  { helpWidth = 80
  , helpShowAll = False
  , helpStyle = defaultStyle
  }

-- | Set the width
setWidth :: Int -> Help -> Help
setWidth w h = h { helpWidth = w }

-- | Set the style
setStyle :: HelpStyle -> Help -> Help
setStyle s h = h { helpStyle = s }

-- | Set whether to show all bindings
setShowAll :: Bool -> Help -> Help
setShowAll a h = h { helpShowAll = a }

-- | Update the help component
update :: HelpMsg -> Help -> Help
update msg h = case msg of
  ToggleShowAll -> h { helpShowAll = not (helpShowAll h) }

-- | Render help view based on current state
view :: KeyMap km => Help -> km -> ByteString
view h km
  | helpShowAll h = fullHelpView h km
  | otherwise = shortHelpView h km

-- | Render short help (single line)
shortHelpView :: KeyMap km => Help -> km -> ByteString
shortHelpView _h km = 
  let bindings = filter enabled (shortHelp km)
      items = fmap renderBinding bindings
      separator = " • "
  in TE.encodeUtf8 $ T.intercalate separator items

-- | Render full help (multi-column)
fullHelpView :: KeyMap km => Help -> km -> ByteString
fullHelpView _h km =
  let columns = fullHelp km
      rendered = fmap (fmap renderBinding . filter enabled) columns
      lines' = fmap (T.intercalate "    ") (transpose rendered)
  in TE.encodeUtf8 $ T.unlines lines'

-- | Render a single binding
renderBinding :: Binding -> Text
renderBinding b = 
  let (keyDesc, actionDesc) = help b
  in keyDesc <> " " <> actionDesc

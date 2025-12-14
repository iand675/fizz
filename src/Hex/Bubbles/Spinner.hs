{-# LANGUAGE StrictData #-}
{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Hex.Bubbles.Spinner
-- Description : Loading spinner component
-- License     : BSD-3-Clause
--
-- Animated loading spinners. Port of bubbles/spinner.
--
-- = Usage
--
-- @
-- let spinner = newSpinner Dots
-- let (spinner', cmd) = update Tick spinner
-- view spinner'
-- @

module Hex.Bubbles.Spinner
  ( -- * Types
    Spinner(..)
  , SpinnerStyle(..)
  , SpinnerMsg(..)

    -- * Construction
  , newSpinner

    -- * Update
  , update

    -- * View
  , view

    -- * Styles
  , dots
  , line
  , pulse
  , points
  , globe
  , moon
  , monkey
  , meter
  , hamburger
  ) where

import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Vector (Vector)
import qualified Data.Vector as V
import GHC.Generics (Generic)

-- | A loading spinner
data Spinner = Spinner
  { spinnerStyle :: !SpinnerStyle
  , spinnerFrame :: !Int
  } deriving (Show, Eq, Generic)

instance NFData Spinner

-- | Spinner animation frames
data SpinnerStyle = SpinnerStyle
  { spinnerFrames :: !(Vector ByteString)
  , spinnerFPS    :: !Int  -- ^ Frames per second
  } deriving (Show, Eq, Generic)

instance NFData SpinnerStyle

-- | Spinner messages
data SpinnerMsg
  = Tick  -- ^ Advance to next frame
  deriving (Show, Eq)

-- | Create a new spinner with given style
newSpinner :: SpinnerStyle -> Spinner
newSpinner style = Spinner
  { spinnerStyle = style
  , spinnerFrame = 0
  }

-- | Update the spinner
update :: SpinnerMsg -> Spinner -> Spinner
update Tick s = s { spinnerFrame = (spinnerFrame s + 1) `mod` frameCount }
  where
    frameCount = V.length (spinnerFrames (spinnerStyle s))

-- | Render the spinner
view :: Spinner -> ByteString
view s = spinnerFrames (spinnerStyle s) V.! spinnerFrame s

-- Built-in spinner styles (matching bubbles)

dots :: SpinnerStyle
dots = SpinnerStyle
  { spinnerFrames = V.fromList ["⣾", "⣽", "⣻", "⢿", "⡿", "⣟", "⣯", "⣷"]
  , spinnerFPS = 10
  }

line :: SpinnerStyle
line = SpinnerStyle
  { spinnerFrames = V.fromList ["|", "/", "-", "\\"]
  , spinnerFPS = 10
  }

pulse :: SpinnerStyle
pulse = SpinnerStyle
  { spinnerFrames = V.fromList ["█", "▓", "▒", "░", "▒", "▓"]
  , spinnerFPS = 8
  }

points :: SpinnerStyle
points = SpinnerStyle
  { spinnerFrames = V.fromList ["∙∙∙", "●∙∙", "∙●∙", "∙∙●"]
  , spinnerFPS = 7
  }

globe :: SpinnerStyle
globe = SpinnerStyle
  { spinnerFrames = V.fromList ["🌍", "🌎", "🌏"]
  , spinnerFPS = 4
  }

moon :: SpinnerStyle
moon = SpinnerStyle
  { spinnerFrames = V.fromList ["🌑", "🌒", "🌓", "🌔", "🌕", "🌖", "🌗", "🌘"]
  , spinnerFPS = 8
  }

monkey :: SpinnerStyle
monkey = SpinnerStyle
  { spinnerFrames = V.fromList ["🙈", "🙉", "🙊"]
  , spinnerFPS = 3
  }

meter :: SpinnerStyle
meter = SpinnerStyle
  { spinnerFrames = V.fromList
      [ "▱▱▱▱▱▱▱"
      , "▰▱▱▱▱▱▱"
      , "▰▰▱▱▱▱▱"
      , "▰▰▰▱▱▱▱"
      , "▰▰▰▰▱▱▱"
      , "▰▰▰▰▰▱▱"
      , "▰▰▰▰▰▰▱"
      , "▰▰▰▰▰▰▰"
      ]
  , spinnerFPS = 10
  }

hamburger :: SpinnerStyle
hamburger = SpinnerStyle
  { spinnerFrames = V.fromList ["☱", "☲", "☴", "☲"]
  , spinnerFPS = 3
  }


{-# LANGUAGE StrictData #-}
{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Fizz.Bubbles.Spinner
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

module Fizz.Bubbles.Spinner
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
  , miniDot
  , line
  , jump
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
import Data.Vector (Vector)
import qualified Data.Vector as V
import GHC.Generics (Generic)

import Fizz.Sequence (utf8)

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
  { spinnerFrames = V.fromList $ map utf8 ["⣾", "⣽", "⣻", "⢿", "⡿", "⣟", "⣯", "⣷"]
  , spinnerFPS = 10
  }

-- | @GoRef bubbles/spinner/spinner.go:MiniDot
miniDot :: SpinnerStyle
miniDot = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["⠋", "⠙", "⠹", "⠸", "⠼", "⠴", "⠦", "⠧", "⠇", "⠏"]
  , spinnerFPS = 12
  }

line :: SpinnerStyle
line = SpinnerStyle
  { spinnerFrames = V.fromList ["|", "/", "-", "\\"]
  , spinnerFPS = 10
  }

-- | @GoRef bubbles/spinner/spinner.go:Jump
jump :: SpinnerStyle
jump = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["⢄", "⢂", "⢁", "⡁", "⡈", "⡐", "⡠"]
  , spinnerFPS = 10
  }

pulse :: SpinnerStyle
pulse = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["█", "▓", "▒", "░", "▒", "▓"]
  , spinnerFPS = 8
  }

points :: SpinnerStyle
points = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["∙∙∙", "●∙∙", "∙●∙", "∙∙●"]
  , spinnerFPS = 7
  }

globe :: SpinnerStyle
globe = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["🌍", "🌎", "🌏"]
  , spinnerFPS = 4
  }

moon :: SpinnerStyle
moon = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["🌑", "🌒", "🌓", "🌔", "🌕", "🌖", "🌗", "🌘"]
  , spinnerFPS = 8
  }

monkey :: SpinnerStyle
monkey = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8 ["🙈", "🙉", "🙊"]
  , spinnerFPS = 3
  }

meter :: SpinnerStyle
meter = SpinnerStyle
  { spinnerFrames = V.fromList $ map utf8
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
  { spinnerFrames = V.fromList $ map utf8 ["☱", "☲", "☴", "☲"]
  , spinnerFPS = 3
  }


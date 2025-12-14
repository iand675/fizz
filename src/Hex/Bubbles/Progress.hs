{-# LANGUAGE StrictData #-}
{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Hex.Bubbles.Progress
-- Description : Progress bar component
-- License     : BSD-3-Clause
--
-- Progress bar indicator. Port of bubbles/progress.

module Hex.Bubbles.Progress
  ( -- * Types
    Progress
  , ProgressMsg(..)
  , ProgressStyle(..)

    -- * Construction
  , newProgress
  , defaultStyle

    -- * Accessors
  , percent

    -- * Modification
  , setPercent
  , setWidth

    -- * Update
  , update

    -- * View
  , view
  ) where

import Control.DeepSeq (NFData)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)

-- | Progress bar style
data ProgressStyle = ProgressStyle
  { psFullChar  :: !Char    -- ^ Character for filled portion
  , psEmptyChar :: !Char    -- ^ Character for empty portion
  , psLeftCap   :: !Text    -- ^ Left end cap
  , psRightCap  :: !Text    -- ^ Right end cap
  } deriving (Show, Eq, Generic)

instance NFData ProgressStyle

-- | Default progress style
defaultStyle :: ProgressStyle
defaultStyle = ProgressStyle
  { psFullChar = '█'
  , psEmptyChar = '░'
  , psLeftCap = ""
  , psRightCap = ""
  }

-- | A progress bar
data Progress = Progress
  { pPercent :: !Double     -- ^ Progress percentage (0.0 - 1.0)
  , pWidth   :: !Int        -- ^ Width in characters
  , pStyle   :: !ProgressStyle
  } deriving (Show, Eq, Generic)

instance NFData Progress

-- | Progress bar messages
data ProgressMsg
  = SetPercent !Double
  | IncrPercent !Double
  | DecrPercent !Double
  deriving (Show, Eq)

-- | Create a new progress bar
newProgress :: Int -> Progress
newProgress w = Progress
  { pPercent = 0
  , pWidth = w
  , pStyle = defaultStyle
  }

-- | Get current percentage
percent :: Progress -> Double
percent = pPercent

-- | Set percentage (clamped to 0.0-1.0)
setPercent :: Double -> Progress -> Progress
setPercent p pr = pr { pPercent = max 0 (min 1 p) }

-- | Set width
setWidth :: Int -> Progress -> Progress
setWidth w pr = pr { pWidth = w }

-- | Update the progress bar
update :: ProgressMsg -> Progress -> Progress
update msg pr = case msg of
  SetPercent p -> setPercent p pr
  IncrPercent d -> setPercent (pPercent pr + d) pr
  DecrPercent d -> setPercent (pPercent pr - d) pr

-- | Render the progress bar
view :: Progress -> ByteString
view pr =
  let
    style = pStyle pr
    barWidth = pWidth pr - T.length (psLeftCap style) - T.length (psRightCap style)
    filled = round (pPercent pr * fromIntegral barWidth)
    empty = barWidth - filled
    bar = T.concat
      [ psLeftCap style
      , T.replicate filled (T.singleton (psFullChar style))
      , T.replicate empty (T.singleton (psEmptyChar style))
      , psRightCap style
      ]
  in
    TE.encodeUtf8 bar


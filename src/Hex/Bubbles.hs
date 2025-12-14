{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Bubbles
-- Description : Reusable TUI components
-- License     : BSD-3-Clause
--
-- A collection of reusable terminal UI components.
-- This is a faithful port of bubbles.
--
-- Each component follows the Tea pattern (init, update, view).
-- Import specific component modules for their update/view functions.

module Hex.Bubbles
  ( -- * Component Modules
    -- 
    -- Import these modules directly to access their update/view functions:
    --
    -- @
    -- import qualified Hex.Bubbles.Spinner as Spinner
    -- import qualified Hex.Bubbles.TextInput as TextInput
    -- @
    
    -- ** Spinner
    module Hex.Bubbles.Spinner
    
    -- ** TextInput
    -- See 'Hex.Bubbles.TextInput'
    
    -- ** Viewport
    -- See 'Hex.Bubbles.Viewport'
    
    -- ** Progress
    -- See 'Hex.Bubbles.Progress'
    
    -- ** List
    -- See 'Hex.Bubbles.List'
  ) where

-- Note: We only re-export Spinner here. Other modules have conflicting
-- update/view names and should be imported qualified.
import Hex.Bubbles.Spinner

{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles
-- Description : Reusable TUI components
-- License     : BSD-3-Clause
--
-- A collection of reusable terminal UI components.
-- This is a faithful port of bubbles.
--
-- Each component follows the Tea pattern (init, update, view).
-- Import specific component modules for their update/view functions.

module Fizz.Bubbles
  ( -- * Component Modules
    -- 
    -- Import these modules directly to access their update/view functions:
    --
    -- @
    -- import qualified Fizz.Bubbles.Spinner as Spinner
    -- import qualified Fizz.Bubbles.TextInput as TextInput
    -- @
    
    -- ** Spinner
    module Fizz.Bubbles.Spinner
    
    -- ** TextInput
    -- See 'Fizz.Bubbles.TextInput'
    
    -- ** Viewport
    -- See 'Fizz.Bubbles.Viewport'
    
    -- ** Progress
    -- See 'Fizz.Bubbles.Progress'
    
    -- ** List
    -- See 'Fizz.Bubbles.List'
  ) where

-- Note: We only re-export Spinner here. Other modules have conflicting
-- update/view names and should be imported qualified.
import Fizz.Bubbles.Spinner

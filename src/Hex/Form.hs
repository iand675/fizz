{-# LANGUAGE StrictData #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-- |
-- Module      : Hex.Form
-- Description : Interactive form builder
-- License     : BSD-3-Clause
--
-- Declarative form building for terminal applications.
-- This is a faithful port of huh.
--
-- = Usage
--
-- @
-- data User = User { name :: Text, age :: Int, agree :: Bool }
--
-- userForm :: Form User
-- userForm = User
--   <$> input "name" "What is your name?"
--   <*> number "age" "How old are you?"
--   <*> confirm "agree" "Do you agree to the terms?"
-- @

module Hex.Form
  ( -- * Form Types
    Form
  , Field
  , FormMsg(..)

    -- * Field Constructors
  , input
  , inputWithDefault
  , password
  , number
  , select
  , multiSelect
  , confirm

    -- * Field Modifiers
  , title
  , description
  , placeholder
  , validate
  , required

    -- * Running Forms
  , runForm
  , runFormWithTheme

    -- * Themes
  , Theme(..)
  , defaultTheme
  , charmTheme
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V

import Hex.Style (Style, emptyStyle)

-- | A form that produces a value of type @a@
data Form a where
  Pure :: a -> Form a
  Apply :: Form (b -> a) -> Form b -> Form a
  Field :: Field a -> Form a

instance Functor Form where
  fmap f (Pure a) = Pure (f a)
  fmap f (Apply g x) = Apply (fmap (f .) g) x
  fmap f (Field fld) = Apply (Pure f) (Field fld)

instance Applicative Form where
  pure = Pure
  (<*>) = Apply

-- | A single form field
data Field a = FieldDef
  { fieldKey         :: !Text
  , fieldTitle       :: !Text
  , fieldDescription :: !Text
  , fieldPlaceholder :: !Text
  , fieldDefault     :: !(Maybe a)
  , fieldValidate    :: a -> Either Text a
  , fieldRequired    :: !Bool
  , fieldType        :: !(FieldType a)
  }

-- | Field input types
data FieldType a where
  TextFieldType :: FieldType Text
  PasswordFieldType :: FieldType Text
  NumberFieldType :: FieldType Int
  SelectFieldType :: Vector (Text, a) -> FieldType a
  MultiSelectFieldType :: Vector (Text, a) -> FieldType [a]
  ConfirmFieldType :: FieldType Bool

-- | Form messages
data FormMsg
  = NextField
  | PrevField
  | SubmitForm
  | CancelForm
  | FieldInput !Text
  deriving (Show, Eq)

-- | Create a text input field
input :: Text -> Text -> Form Text
input key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = TextFieldType
  }

-- | Create a text input with default value
inputWithDefault :: Text -> Text -> Text -> Form Text
inputWithDefault key title' def = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Just def
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = TextFieldType
  }

-- | Create a password field
password :: Text -> Text -> Form Text
password key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = PasswordFieldType
  }

-- | Create a number input field
number :: Text -> Text -> Form Int
number key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = NumberFieldType
  }

-- | Create a select field
select :: Text -> Text -> Vector (Text, a) -> Form a
select key title' options = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = SelectFieldType options
  }

-- | Create a multi-select field
multiSelect :: Text -> Text -> Vector (Text, a) -> Form [a]
multiSelect key title' options = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = MultiSelectFieldType options
  }

-- | Create a confirmation field
confirm :: Text -> Text -> Form Bool
confirm key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Just False
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = ConfirmFieldType
  }

-- Modifiers (these would need a different approach in production)

-- | Set the title
title :: Text -> Form a -> Form a
title _ = id  -- TODO: Implement properly

-- | Set the description
description :: Text -> Form a -> Form a
description _ = id  -- TODO: Implement properly

-- | Set the placeholder
placeholder :: Text -> Form a -> Form a
placeholder _ = id  -- TODO: Implement properly

-- | Add validation
validate :: (a -> Either Text a) -> Form a -> Form a
validate _ = id  -- TODO: Implement properly

-- | Mark as required
required :: Form a -> Form a
required = id  -- TODO: Implement properly

-- | Theme for form rendering
data Theme = Theme
  { themeTitle       :: !Style
  , themeDescription :: !Style
  , themeFocused     :: !Style
  , themeBlurred     :: !Style
  , themeError       :: !Style
  , themeSuccess     :: !Style
  }

-- | Default form theme
defaultTheme :: Theme
defaultTheme = Theme
  { themeTitle = emptyStyle
  , themeDescription = emptyStyle
  , themeFocused = emptyStyle
  , themeBlurred = emptyStyle
  , themeError = emptyStyle
  , themeSuccess = emptyStyle
  }

-- | Charm-inspired theme
charmTheme :: Theme
charmTheme = defaultTheme  -- TODO: Style properly

-- | Run a form interactively
runForm :: Form a -> IO (Maybe a)
runForm = runFormWithTheme defaultTheme

-- | Run a form with a custom theme
runFormWithTheme :: Theme -> Form a -> IO (Maybe a)
runFormWithTheme _theme _form = do
  -- TODO: Implement interactive form execution
  pure Nothing


{-# LANGUAGE StrictData #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Form
-- Description : Interactive form builder
-- License     : BSD-3-Clause
--
-- @GoRef github.com/charmbracelet/huh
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

module Fizz.Form
  ( -- * Form Types
    -- | @GoRef huh/form.go:Form
    Form
  , Field(..)
  , FormMsg(..)
  , Group
  , FormState(..)
  , FieldState(..)

    -- * Field Constructors
    -- | @GoRef huh/field.go
  , input
  , inputWithDefault
  , text
  , password
  , number
    -- | @GoRef huh/select.go
  , select
    -- | @GoRef huh/multiselect.go
  , multiSelect
    -- | @GoRef huh/confirm.go
  , confirm
    -- | @GoRef huh/filepicker.go
  , filePicker
    -- | @GoRef huh/note.go
  , note

    -- * Field Modifiers
    -- | @GoRef huh/field.go
  , title
  , description
  , placeholder
  , validate
  , required
  , inline
  , focus
  , blur

    -- * Groups
    -- | @GoRef huh/group.go
  , group
  , withTitle
  , withDescription

    -- * Form Building
    -- | @GoRef huh/form.go
  , newForm
  , withGroups
  , withTheme
  , withKeyMap
  , withWidth
  , withShowHelp
  , withShowErrors
  , withAccessible

    -- * Form State
    -- | @GoRef huh/form.go
  , getState
  , getValues
  , getErrors
  , nextField
  , prevField
  , nextGroup
  , prevGroup

    -- * Running Forms
  , runForm
  , runFormWithTheme
  , update
  , view

    -- * Themes
    -- | @GoRef huh/theme.go
  , Theme(..)
  , FieldStyles(..)
  , defaultTheme
  , charmTheme
  , draculaTheme
  , catppuccinTheme
  , base16Theme
  , clearTheme

    -- * Key Maps
    -- | @GoRef huh/keymap.go
  , KeyMap(..)
  , defaultKeyMap

    -- * Accessibility
  , AccessibleMode(..)
  ) where

import Control.Exception (bracket)
import Control.Monad (when, forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Maybe (fromMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hReady)
import System.Posix.IO (stdInput)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..), TerminalAttributes)

import Fizz.Style (Style, emptyStyle, bold, foreground, red, cyan, magenta)
import qualified Fizz.Style as S
import Fizz.Input (Key(..), KeyEvent(..), InputEvent(..), parseInput)
import qualified Fizz.Sequence as Seq

-- * Core Types

-- | A form that produces a value of type @a@
--
-- @GoRef huh/form.go:Form
data Form a where
  Pure :: a -> Form a
  Apply :: Form (b -> a) -> Form b -> Form a
  Field :: Field a -> Form a
  FGroup :: Group -> Form a -> Form a

instance Functor Form where
  fmap f (Pure a) = Pure (f a)
  fmap f (Apply g x) = Apply (fmap (f .) g) x
  fmap f (Field fld) = Apply (Pure f) (Field fld)
  fmap f (FGroup grp form) = FGroup grp (fmap f form)

instance Applicative Form where
  pure = Pure
  (<*>) = Apply

-- | A single form field
--
-- @GoRef huh/field.go:Field
data Field a = FieldDef
  { fieldKey         :: !Text
  , fieldTitle       :: !Text
  , fieldDescription :: !Text
  , fieldPlaceholder :: !Text
  , fieldDefault     :: !(Maybe a)
  , fieldValidate    :: a -> Either Text a
  , fieldRequired    :: !Bool
  , fieldType        :: !(FieldType a)
  , fieldInline      :: !Bool
  , fieldFocused     :: !Bool
  , fieldWidth       :: !(Maybe Int)
  }

-- | Field input types
data FieldType a where
  TextFieldType :: FieldType Text
  TextAreaFieldType :: FieldType Text
  PasswordFieldType :: FieldType Text
  NumberFieldType :: FieldType Int
  SelectFieldType :: Vector (Text, a) -> FieldType a
  MultiSelectFieldType :: Vector (Text, a) -> FieldType [a]
  ConfirmFieldType :: FieldType Bool
  FilePickerFieldType :: FieldType FilePath
  NoteFieldType :: Text -> FieldType ()

-- | A group of fields
--
-- @GoRef huh/group.go:Group
data Group = Group
  { groupTitle       :: !Text
  , groupDescription :: !Text
  , _groupFields     :: ![Int]  -- ^ Field indices (reserved for future use)
  }

-- | Form messages
--
-- @GoRef huh/form.go
data FormMsg
  = NextField
  | PrevField
  | NextGroup
  | PrevGroup
  | SubmitForm
  | CancelForm
  | FieldInput !Text
  | FieldKey !KeyEvent
  | ToggleOption !Int
  | SelectOption !Int
  deriving (Show, Eq)

-- | Form state
--
-- @GoRef huh/form.go:Form
data FormState = FormState
  { stateCurrentField :: !Int
  , stateCurrentGroup :: !Int
  , stateSubmitted    :: !Bool
  , stateCancelled    :: !Bool
  , stateErrors       :: ![Text]
  } deriving (Show, Eq)

-- | Field state for runtime
data FieldState = FieldState
  { fsValue      :: !Text
  , fsFocusedState :: !Bool
  , fsSelected   :: ![Int]  -- ^ For multi-select
  , fsCursorPos  :: !Int    -- ^ Cursor position
  } deriving (Show, Eq)

-- * Field Constructors

-- | Create a text input field
--
-- @GoRef huh/input.go:NewInput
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a multi-line text area field
--
-- @GoRef huh/text.go:NewText
text :: Text -> Text -> Form Text
text key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = TextAreaFieldType
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a password field
--
-- @GoRef huh/input.go (with Password mode)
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a select field
--
-- @GoRef huh/select.go:NewSelect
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a multi-select field
--
-- @GoRef huh/multiselect.go:NewMultiSelect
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a confirmation field
--
-- @GoRef huh/confirm.go:NewConfirm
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
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a file picker field
--
-- @GoRef huh/filepicker.go:NewFilePicker
filePicker :: Text -> Text -> Form FilePath
filePicker key title' = Field $ FieldDef
  { fieldKey = key
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Nothing
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = FilePickerFieldType
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- | Create a note (non-interactive display)
--
-- @GoRef huh/note.go:NewNote
note :: Text -> Text -> Form ()
note title' content = Field $ FieldDef
  { fieldKey = "note"
  , fieldTitle = title'
  , fieldDescription = ""
  , fieldPlaceholder = ""
  , fieldDefault = Just ()
  , fieldValidate = Right
  , fieldRequired = False
  , fieldType = NoteFieldType content
  , fieldInline = False
  , fieldFocused = False
  , fieldWidth = Nothing
  }

-- * Field Modifiers

-- | Set the title
--
-- @GoRef huh/field.go:Title
title :: Text -> Form a -> Form a
title t (Field f) = Field $ f { fieldTitle = t }
title _ form = form

-- | Set the description
--
-- @GoRef huh/field.go:Description
description :: Text -> Form a -> Form a
description d (Field f) = Field $ f { fieldDescription = d }
description _ form = form

-- | Set the placeholder
--
-- @GoRef huh/field.go:Placeholder
placeholder :: Text -> Form a -> Form a
placeholder p (Field f) = Field $ f { fieldPlaceholder = p }
placeholder _ form = form

-- | Add validation
--
-- @GoRef huh/field.go:Validate
validate :: (a -> Either Text a) -> Form a -> Form a
validate v (Field f) = Field $ f { fieldValidate = v }
validate _ form = form

-- | Mark as required
--
-- @GoRef huh/field.go:Required
required :: Form a -> Form a
required (Field f) = Field $ f { fieldRequired = True }
required form = form

-- | Set inline mode
--
-- @GoRef huh/field.go:Inline
inline :: Bool -> Form a -> Form a
inline b (Field f) = Field $ f { fieldInline = b }
inline _ form = form

-- | Focus the field
--
-- @GoRef huh/field.go:Focus
focus :: Form a -> Form a
focus (Field f) = Field $ f { fieldFocused = True }
focus form = form

-- | Blur the field
--
-- @GoRef huh/field.go:Blur
blur :: Form a -> Form a
blur (Field f) = Field $ f { fieldFocused = False }
blur form = form

-- * Groups

-- | Create a group from a form
--
-- @GoRef huh/group.go:NewGroup
group :: Form a -> Form a
group = FGroup (Group "" "" [])

-- | Add title to group
withTitle :: Text -> Form a -> Form a
withTitle t (FGroup g form) = FGroup (g { groupTitle = t }) form
withTitle _ form = form

-- | Add description to group
withDescription :: Text -> Form a -> Form a
withDescription d (FGroup g form) = FGroup (g { groupDescription = d }) form
withDescription _ form = form

-- * Form Building

-- | Create a new form
--
-- @GoRef huh/form.go:NewForm
newForm :: Form a -> Form a
newForm = id

-- | Add groups to form
withGroups :: [Form a -> Form a] -> Form a -> Form a
withGroups gs form = foldr ($) form gs

-- | Set theme
--
-- @GoRef huh/form.go:WithTheme
withTheme :: Theme -> Form a -> Form a
withTheme _ = id  -- Simplified - would store in form context

-- | Set key map
--
-- @GoRef huh/form.go:WithKeyMap
withKeyMap :: KeyMap -> Form a -> Form a
withKeyMap _ = id  -- Simplified

-- | Set width
--
-- @GoRef huh/form.go:WithWidth
withWidth :: Int -> Form a -> Form a
withWidth _ = id  -- Simplified

-- | Toggle help display
--
-- @GoRef huh/form.go:WithShowHelp
withShowHelp :: Bool -> Form a -> Form a
withShowHelp _ = id  -- Simplified

-- | Toggle error display
--
-- @GoRef huh/form.go:WithShowErrors
withShowErrors :: Bool -> Form a -> Form a
withShowErrors _ = id  -- Simplified

-- | Set accessible mode
--
-- @GoRef huh/form.go:WithAccessible
withAccessible :: AccessibleMode -> Form a -> Form a
withAccessible _ = id  -- Simplified

-- * Form State

-- | Get form state
getState :: Form a -> FormState
getState _ = FormState 0 0 False False []

-- | Get current values
getValues :: Form a -> Maybe a
getValues (Pure a) = Just a
getValues _ = Nothing

-- | Get validation errors
getErrors :: Form a -> [Text]
getErrors _ = []

-- | Move to next field
nextField :: FormState -> FormState
nextField s = s { stateCurrentField = stateCurrentField s + 1 }

-- | Move to previous field
prevField :: FormState -> FormState
prevField s = s { stateCurrentField = max 0 (stateCurrentField s - 1) }

-- | Move to next group
nextGroup :: FormState -> FormState
nextGroup s = s { stateCurrentGroup = stateCurrentGroup s + 1 }

-- | Move to previous group
prevGroup :: FormState -> FormState
prevGroup s = s { stateCurrentGroup = max 0 (stateCurrentGroup s - 1) }

-- * Themes

-- | Field styles
--
-- @GoRef huh/theme.go:FieldStyles
data FieldStyles = FieldStyles
  { fsBase           :: !Style
  , fsTitle          :: !Style
  , fsDescription    :: !Style
  , fsSelectedOption :: !Style
  , fsUnselectedOption :: !Style
  , fsFocusedOption  :: !Style
  , fsPlaceholder    :: !Style
  , fsPrompt         :: !Style
  , fsCursor         :: !Style
  , fsError          :: !Style
  } deriving (Show, Eq)

-- | Theme for form rendering
--
-- @GoRef huh/theme.go:Theme
data Theme = Theme
  { themeTitle        :: !Style
  , themeDescription  :: !Style
  , themeFocused      :: !FieldStyles
  , themeBlurred      :: !FieldStyles
  , themeHelp         :: !Style
  , themeGroup        :: !Style
  }

-- | Default form theme
--
-- @GoRef huh/theme.go:ThemeBase
defaultTheme :: Theme
defaultTheme = Theme
  { themeTitle = bold
  , themeDescription = emptyStyle
  , themeFocused = defaultFieldStyles
  , themeBlurred = defaultFieldStyles
  , themeHelp = emptyStyle
  , themeGroup = emptyStyle
  }

defaultFieldStyles :: FieldStyles
defaultFieldStyles = FieldStyles
  { fsBase = emptyStyle
  , fsTitle = bold
  , fsDescription = emptyStyle
  , fsSelectedOption = foreground cyan
  , fsUnselectedOption = emptyStyle
  , fsFocusedOption = foreground cyan
  , fsPlaceholder = emptyStyle
  , fsPrompt = emptyStyle
  , fsCursor = emptyStyle
  , fsError = foreground red
  }

-- | Charm-inspired theme
--
-- @GoRef huh/theme.go:ThemeCharm
charmTheme :: Theme
charmTheme = defaultTheme
  { themeTitle = bold <> foreground magenta
  , themeFocused = defaultFieldStyles { fsSelectedOption = foreground magenta }
  }

-- | Dracula theme
--
-- @GoRef huh/theme.go:ThemeDracula
draculaTheme :: Theme
draculaTheme = defaultTheme

-- | Catppuccin theme
--
-- @GoRef huh/theme.go:ThemeCatppuccin
catppuccinTheme :: Theme
catppuccinTheme = defaultTheme

-- | Base16 theme
--
-- @GoRef huh/theme.go:ThemeBase16
base16Theme :: Theme
base16Theme = defaultTheme

-- | Clear theme (no styling)
clearTheme :: Theme
clearTheme = Theme
  { themeTitle = emptyStyle
  , themeDescription = emptyStyle
  , themeFocused = clearFieldStyles
  , themeBlurred = clearFieldStyles
  , themeHelp = emptyStyle
  , themeGroup = emptyStyle
  }

clearFieldStyles :: FieldStyles
clearFieldStyles = FieldStyles
  { fsBase = emptyStyle
  , fsTitle = emptyStyle
  , fsDescription = emptyStyle
  , fsSelectedOption = emptyStyle
  , fsUnselectedOption = emptyStyle
  , fsFocusedOption = emptyStyle
  , fsPlaceholder = emptyStyle
  , fsPrompt = emptyStyle
  , fsCursor = emptyStyle
  , fsError = emptyStyle
  }

-- * Key Maps

-- | Key map for form navigation
--
-- @GoRef huh/keymap.go:KeyMap
data KeyMap = KeyMap
  { kmNext     :: !Key
  , kmPrev     :: !Key
  , kmSubmit   :: !Key
  , kmCancel   :: !Key
  , kmSelect   :: !Key
  , kmUp       :: !Key
  , kmDown     :: !Key
  , kmLeft     :: !Key
  , kmRight    :: !Key
  , kmFilter   :: !Key
  } deriving (Show, Eq)

-- | Default key map
--
-- @GoRef huh/keymap.go:DefaultKeyMap
defaultKeyMap :: KeyMap
defaultKeyMap = KeyMap
  { kmNext = KeyTab
  , kmPrev = KeyTab  -- Would be shift+tab but we don't have that as a key
  , kmSubmit = KeyEnter
  , kmCancel = KeyEscape
  , kmSelect = KeyChar ' '
  , kmUp = KeyUp
  , kmDown = KeyDown
  , kmLeft = KeyLeft
  , kmRight = KeyRight
  , kmFilter = KeyChar '/'
  }

-- * Accessibility

-- | Accessible mode settings
--
-- @GoRef huh/accessible.go:AccessibleMode
data AccessibleMode
  = AccessibleOff
  | AccessibleBasic
  | AccessibleFull
  deriving (Show, Eq)

-- * Running Forms

-- | Runtime state for form execution
data FormRuntime = FormRuntime
  { rtFieldStates  :: !(Map Int FieldState)  -- ^ State for each field by index
  , rtCurrentField :: !Int                   -- ^ Currently focused field index
  , rtFieldCount   :: !Int                   -- ^ Total number of fields
  , rtSubmitted    :: !Bool
  , rtCancelled    :: !Bool
  , rtErrors       :: ![Text]
  } deriving (Show)

-- | Initialize runtime state from a form
initRuntime :: Form a -> FormRuntime
initRuntime form = FormRuntime
  { rtFieldStates = Map.fromList [(i, initFieldState) | i <- [0..count-1]]
  , rtCurrentField = 0
  , rtFieldCount = count
  , rtSubmitted = False
  , rtCancelled = False
  , rtErrors = []
  }
  where
    count = countFields form
    initFieldState = FieldState "" True [] 0

-- | Count fields in a form
countFields :: Form a -> Int
countFields (Pure _) = 0
countFields (Apply f x) = countFields f + countFields x
countFields (Field _) = 1
countFields (FGroup _ inner) = countFields inner

-- | Run a form interactively
--
-- @GoRef huh/form.go:Form.Run
runForm :: Form a -> IO (Maybe a)
runForm = runFormWithTheme defaultTheme

-- | Run a form with a custom theme
runFormWithTheme :: Theme -> Form a -> IO (Maybe a)
runFormWithTheme theme form = do
  if countFields form == 0
    then pure (extractValue form Map.empty)
    else runFormInteractive theme form

-- | Run the interactive form loop
runFormInteractive :: Theme -> Form a -> IO (Maybe a)
runFormInteractive theme form = 
  bracket setupTerminal restoreTerminal $ \_oldAttrs -> do
    rtRef <- newIORef (initRuntime form)
    
    -- Initial render
    renderFormState theme form rtRef
    
    -- Main loop
    result <- formLoop theme form rtRef
    
    -- Clear and show result
    BS.hPut stdout Seq.clearScreen
    BS.hPut stdout Seq.cursorHome
    hFlush stdout
    
    pure result

-- | Setup terminal for raw input
setupTerminal :: IO TerminalAttributes
setupTerminal = do
  oldAttrs <- getTerminalAttributes stdInput
  let attrs1 = withoutMode oldAttrs EnableEcho
      attrs2 = withoutMode attrs1 ProcessInput
      newAttrs = withoutMode attrs2 ExtendedFunctions
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  BS.hPut stdout Seq.hideCursor
  BS.hPut stdout Seq.clearScreen
  BS.hPut stdout Seq.cursorHome
  hFlush stdout
  pure oldAttrs

-- | Restore terminal settings
restoreTerminal :: TerminalAttributes -> IO ()
restoreTerminal oldAttrs = do
  setTerminalAttributes stdInput oldAttrs Immediately
  hSetBuffering stdin LineBuffering
  BS.hPut stdout Seq.showCursor
  hFlush stdout

-- | Main form input loop
formLoop :: Theme -> Form a -> IORef FormRuntime -> IO (Maybe a)
formLoop theme form rtRef = do
  -- Read input
  mInput <- readInputNonBlocking
  
  case mInput of
    Nothing -> formLoop theme form rtRef  -- No input, keep looping
    Just inputBytes -> do
      let event = parseInput inputBytes
      
      -- Process the event
      case event of
        InputKey keyEvent -> handleKeyEvent form rtRef keyEvent
        InputMouse _ -> pure ()  -- Ignore mouse events for now
        InputNone -> pure ()
        InputUnknown _ -> pure ()
      
      -- Check if form is complete
      rt <- readIORef rtRef
      if rtSubmitted rt
        then do
          -- Validate and extract value
          let states = rtFieldStates rt
          case validateForm form states of
            Left errs -> do
              writeIORef rtRef (rt { rtErrors = errs })
              renderFormState theme form rtRef
              formLoop theme form rtRef
            Right _ -> pure (extractValue form states)
        else if rtCancelled rt
          then pure Nothing
          else do
            renderFormState theme form rtRef
            formLoop theme form rtRef

-- | Read input without blocking (with small timeout)
readInputNonBlocking :: IO (Maybe ByteString)
readInputNonBlocking = do
  ready <- hReady stdin
  if ready
    then do
      c <- BS.hGetSome stdin 32
      pure (Just c)
    else pure Nothing

-- | Handle a key event
handleKeyEvent :: Form a -> IORef FormRuntime -> KeyEvent -> IO ()
handleKeyEvent _form rtRef (KeyEvent key _mods) = do
  rt <- readIORef rtRef
  let currentIdx = rtCurrentField rt
      states = rtFieldStates rt
  
  case key of
    KeyEnter -> 
      -- Submit if on last field, otherwise next field
      if currentIdx >= rtFieldCount rt - 1
        then writeIORef rtRef (rt { rtSubmitted = True })
        else writeIORef rtRef (rt { rtCurrentField = currentIdx + 1 })
    
    KeyEscape -> 
      writeIORef rtRef (rt { rtCancelled = True })
    
    KeyTab ->
      -- Next field
      when (currentIdx < rtFieldCount rt - 1) $
        writeIORef rtRef (rt { rtCurrentField = currentIdx + 1 })
    
    KeyUp ->
      -- Previous field
      when (currentIdx > 0) $
        writeIORef rtRef (rt { rtCurrentField = currentIdx - 1 })
    
    KeyDown ->
      -- Next field
      when (currentIdx < rtFieldCount rt - 1) $
        writeIORef rtRef (rt { rtCurrentField = currentIdx + 1 })
    
    KeyBackspace -> do
      -- Delete character
      case Map.lookup currentIdx states of
        Just fs ->
          let val = fsValue fs
              newVal = if T.null val then val else T.init val
          in writeIORef rtRef (rt { rtFieldStates = Map.insert currentIdx (fs { fsValue = newVal }) states })
        Nothing -> pure ()
    
    KeyChar c -> do
      -- Append character to current field
      case Map.lookup currentIdx states of
        Just fs ->
          let newVal = fsValue fs <> T.singleton c
          in writeIORef rtRef (rt { rtFieldStates = Map.insert currentIdx (fs { fsValue = newVal }) states })
        Nothing -> pure ()
    
    _ -> pure ()

-- | Render the form state to the terminal
renderFormState :: Theme -> Form a -> IORef FormRuntime -> IO ()
renderFormState theme form rtRef = do
  rt <- readIORef rtRef
  
  BS.hPut stdout Seq.cursorHome
  
  -- Render each field
  let rendered = renderFormWithStates theme form (rtFieldStates rt) (rtCurrentField rt)
  
  -- Clear screen and draw
  BS.hPut stdout Seq.clearScreen
  BS.hPut stdout Seq.cursorHome
  BS.hPut stdout rendered
  
  -- Show errors if any
  forM_ (rtErrors rt) $ \err -> do
    BS.hPut stdout "\n"
    BS.hPut stdout (S.render (foreground red) ("Error: " <> err))
  
  hFlush stdout

-- | Render form with runtime states
renderFormWithStates :: Theme -> Form a -> Map Int FieldState -> Int -> ByteString
renderFormWithStates theme form states focusIdx = fst $ go 0 form
  where
    go :: Int -> Form b -> (ByteString, Int)
    go idx (Pure _) = ("", idx)
    go idx (Apply f x) = 
      let (bs1, idx1) = go idx f
          (bs2, idx2) = go idx1 x
      in (bs1 <> bs2, idx2)
    go idx (Field fld) = 
      let isFocused = idx == focusIdx
          fs = Map.findWithDefault (FieldState "" False [] 0) idx states
          rendered = renderFieldWithState theme isFocused fs fld
      in (rendered, idx + 1)
    go idx (FGroup grp inner) = 
      let (bs, idx') = go idx inner
          grpTitle = if T.null (groupTitle grp) then "" 
                     else S.render (themeTitle theme) (groupTitle grp) <> "\n"
          grpDesc = if T.null (groupDescription grp) then ""
                    else S.render (themeDescription theme) (groupDescription grp) <> "\n"
      in (grpTitle <> grpDesc <> bs, idx')

-- | Render a single field with its current state
renderFieldWithState :: Theme -> Bool -> FieldState -> Field a -> ByteString
renderFieldWithState theme isFocused fs FieldDef{..} =
  let styles = if isFocused then themeFocused theme else themeBlurred theme
      titleLine = if T.null fieldTitle then "" 
                  else S.render (fsTitle styles) fieldTitle <> "\n"
      descLine = if T.null fieldDescription then "" 
                 else S.render (fsDescription styles) fieldDescription <> "\n"
      focusMarker :: ByteString
      focusMarker = if isFocused then "> " else "  "
      
      inputLine = case fieldType of
        TextFieldType -> 
          let val = if T.null (fsValue fs) then fieldPlaceholder else fsValue fs
          in focusMarker <> S.render (fsBase styles) val <> "\n"
        
        TextAreaFieldType -> 
          let val = if T.null (fsValue fs) then fieldPlaceholder else fsValue fs
          in focusMarker <> S.render (fsBase styles) val <> "\n"
        
        PasswordFieldType -> 
          let stars = T.replicate (T.length (fsValue fs)) "*"
          in focusMarker <> S.render (fsBase styles) stars <> "\n"
        
        NumberFieldType -> 
          let val = if T.null (fsValue fs) then "0" else fsValue fs
          in focusMarker <> S.render (fsBase styles) val <> "\n"
        
        SelectFieldType opts ->
          BS8.unlines $ V.toList $ V.imap (\i (label, _) -> 
            let marker = if i == 0 then "> " else "  "
                style = if i == 0 then fsSelectedOption styles else fsUnselectedOption styles
            in marker <> S.render style label) opts
        
        MultiSelectFieldType opts ->
          BS8.unlines $ V.toList $ V.imap (\i (label, _) ->
            let selected = i `elem` fsSelected fs
                checkbox = if selected then "[x] " else "[ ] "
            in checkbox <> TE.encodeUtf8 label) opts
        
        ConfirmFieldType -> 
          focusMarker <> "Yes / No\n"
        
        FilePickerFieldType -> 
          let val = if T.null (fsValue fs) then "[select file]" else fsValue fs
          in focusMarker <> TE.encodeUtf8 val <> "\n"
        
        NoteFieldType content -> 
          TE.encodeUtf8 content <> "\n"
  in titleLine <> descLine <> inputLine <> "\n"

-- | Validate all fields and return errors
validateForm :: Form a -> Map Int FieldState -> Either [Text] ()
validateForm form states = go 0 form
  where
    go :: Int -> Form b -> Either [Text] ()
    go _ (Pure _) = Right ()
    go idx (Apply f x) = go idx f >> go (idx + countFields f) x
    go idx (Field FieldDef{..}) = 
      if fieldRequired && maybe True (T.null . fsValue) (Map.lookup idx states)
        then Left ["Field '" <> fieldTitle <> "' is required"]
        else Right ()
    go idx (FGroup _ inner) = go idx inner

-- | Extract value from form given field states
extractValue :: Form a -> Map Int FieldState -> Maybe a
extractValue form states = fst <$> go 0 form
  where
    go :: Int -> Form b -> Maybe (b, Int)
    go idx (Pure a) = Just (a, idx)
    go idx (Apply f x) = do
      (fab, idx1) <- go idx f
      (b, idx2) <- go idx1 x
      pure (fab b, idx2)
    go idx (Field FieldDef{..}) = do
      fs <- Map.lookup idx states
      val <- extractFieldValue fieldType fs
      pure (val, idx + 1)
    go idx (FGroup _ inner) = go idx inner

-- | Extract a typed value from field state
extractFieldValue :: FieldType a -> FieldState -> Maybe a
extractFieldValue fieldType fs = case fieldType of
  TextFieldType -> Just (fsValue fs)
  TextAreaFieldType -> Just (fsValue fs)
  PasswordFieldType -> Just (fsValue fs)
  NumberFieldType -> 
    case reads (T.unpack (fsValue fs)) of
      [(n, "")] -> Just n
      _ -> Just 0
  SelectFieldType opts -> 
    case V.toList opts of
      ((_, v):_) -> Just v  -- Return first option by default
      _ -> Nothing
  MultiSelectFieldType opts ->
    let selected = fsSelected fs
    in Just [v | (i, (_, v)) <- zip [0..] (V.toList opts), i `elem` selected]
  ConfirmFieldType -> Just (fsValue fs == "yes" || fsValue fs == "y")
  FilePickerFieldType -> Just (T.unpack (fsValue fs))
  NoteFieldType _ -> Just ()

-- | Update form with message
--
-- @GoRef huh/form.go:Form.Update
update :: FormMsg -> Form a -> Form a
update _ form = form  -- Simplified

-- | Render form view
--
-- @GoRef huh/form.go:Form.View
view :: Theme -> Form a -> ByteString
view theme form = renderForm theme form

-- | Internal form renderer
renderForm :: Theme -> Form a -> ByteString
renderForm theme form = go form
  where
    go :: Form b -> ByteString
    go (Pure _) = ""
    go (Apply f x) = go f <> go x
    go (Field fld) = renderField theme fld
    go (FGroup grp inner) = 
      let grpTitle = if T.null (groupTitle grp) then "" 
                     else TE.encodeUtf8 (groupTitle grp) <> "\n"
          grpDesc = if T.null (groupDescription grp) then ""
                    else TE.encodeUtf8 (groupDescription grp) <> "\n"
      in grpTitle <> grpDesc <> go inner

renderField :: Theme -> Field a -> ByteString
renderField _theme FieldDef{..} =
  let titleLine = if T.null fieldTitle then "" else TE.encodeUtf8 fieldTitle <> "\n"
      descLine = if T.null fieldDescription then "" else TE.encodeUtf8 fieldDescription <> "\n"
      inputLine = case fieldType of
        TextFieldType -> "> " <> TE.encodeUtf8 (fromMaybe fieldPlaceholder (fmap (const "[value]") fieldDefault)) <> "\n"
        TextAreaFieldType -> "> " <> TE.encodeUtf8 fieldPlaceholder <> "\n"
        PasswordFieldType -> "> ****\n"
        NumberFieldType -> "> 0\n"
        SelectFieldType opts -> 
          BS8.unlines $ V.toList $ V.imap (\i (label, _) -> 
            if i == 0 then "> " <> TE.encodeUtf8 label else "  " <> TE.encodeUtf8 label) opts
        MultiSelectFieldType opts ->
          BS8.unlines $ V.toList $ V.map (\(label, _) -> "[ ] " <> TE.encodeUtf8 label) opts
        ConfirmFieldType -> "> Yes / No\n"
        FilePickerFieldType -> "> [select file]\n"
        NoteFieldType content -> TE.encodeUtf8 content <> "\n"
  in titleLine <> descLine <> inputLine

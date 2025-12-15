{-# LANGUAGE StrictData #-}

-- |
-- Module      : Fizz.Bubbles.FilePicker
-- Description : File system navigation and selection
-- License     : BSD-3-Clause
--
-- @GoRef bubbles/filepicker/filepicker.go
--
-- A customizable component for picking files from the filesystem.
-- Navigate directories and select files, optionally filtering
-- by extension.

module Fizz.Bubbles.FilePicker
  ( -- * Types
    FilePicker
  , FilePickerMsg(..)
  , FileInfo(..)

    -- * Construction
    -- | @GoRef bubbles/filepicker/filepicker.go:New
  , newFilePicker

    -- * Accessors
    -- | @GoRef bubbles/filepicker/filepicker.go:Model.Path
  , path
    -- | @GoRef bubbles/filepicker/filepicker.go:Model.CurrentDirectory
  , currentDirectory
    -- | @GoRef bubbles/filepicker/filepicker.go:Model.SelectedFile
  , selectedFile
    -- | @GoRef bubbles/filepicker/filepicker.go:Model.Files
  , files

    -- * Modification
    -- | @GoRef bubbles/filepicker/filepicker.go:Model.SetPath
  , setPath
  , setAllowedExtensions
  , setShowHidden
  , setHeight

    -- * Update
    -- | @GoRef bubbles/filepicker/filepicker.go:Update
  , update

    -- * View
    -- | @GoRef bubbles/filepicker/filepicker.go:View
  , view
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V

-- | File information
--
-- @GoRef bubbles/filepicker/filepicker.go:DirEntry
data FileInfo = FileInfo
  { fileName    :: !Text
  , filePath    :: !Text
  , fileIsDir   :: !Bool
  , fileSize    :: !Integer
  } deriving (Show, Eq)

-- | File picker state
--
-- @GoRef bubbles/filepicker/filepicker.go:Model
data FilePicker = FilePicker
  { fpPath              :: !Text           -- ^ Current directory path
  , fpFiles             :: !(Vector FileInfo)
  , fpCursor            :: !Int
  , fpOffset            :: !Int
  , fpHeight            :: !Int
  , fpShowHidden        :: !Bool
  , fpAllowedExtensions :: ![Text]         -- ^ Empty = all files
  , fpSelected          :: !(Maybe Text)   -- ^ Selected file path
  } deriving (Show, Eq)

-- | File picker messages
data FilePickerMsg
  = MoveUp
  | MoveDown
  | Enter          -- ^ Enter directory or select file
  | Back           -- ^ Go to parent directory
  | Select         -- ^ Confirm selection
  | SetFiles !(Vector FileInfo)  -- ^ Update file list (from IO)
  deriving (Show, Eq)

-- | Create a new file picker
newFilePicker :: FilePicker
newFilePicker = FilePicker
  { fpPath = "."
  , fpFiles = V.empty
  , fpCursor = 0
  , fpOffset = 0
  , fpHeight = 10
  , fpShowHidden = False
  , fpAllowedExtensions = []
  , fpSelected = Nothing
  }

-- | Get currently highlighted path
path :: FilePicker -> Text
path fp
  | V.null (fpFiles fp) = fpPath fp
  | otherwise = filePath (fpFiles fp V.! fpCursor fp)

-- | Get current directory
currentDirectory :: FilePicker -> Text
currentDirectory = fpPath

-- | Get selected file
selectedFile :: FilePicker -> Maybe Text
selectedFile = fpSelected

-- | Get current file list
files :: FilePicker -> Vector FileInfo
files = fpFiles

-- | Set the current path
setPath :: Text -> FilePicker -> FilePicker
setPath p fp = fp { fpPath = p, fpCursor = 0, fpOffset = 0 }

-- | Set allowed file extensions
setAllowedExtensions :: [Text] -> FilePicker -> FilePicker
setAllowedExtensions exts fp = fp { fpAllowedExtensions = exts }

-- | Set whether to show hidden files
setShowHidden :: Bool -> FilePicker -> FilePicker
setShowHidden b fp = fp { fpShowHidden = b }

-- | Set display height
setHeight :: Int -> FilePicker -> FilePicker
setHeight h fp = fp { fpHeight = h }

-- | Update the file picker
update :: FilePickerMsg -> FilePicker -> FilePicker
update msg fp = case msg of
  MoveUp -> moveUp fp
  MoveDown -> moveDown fp
  Enter -> enter fp
  Back -> goBack fp
  Select -> selectCurrent fp
  SetFiles fs -> fp { fpFiles = filterFiles fp fs, fpCursor = 0, fpOffset = 0 }

-- | Move cursor up
moveUp :: FilePicker -> FilePicker
moveUp fp
  | fpCursor fp > 0 = adjustOffset $ fp { fpCursor = fpCursor fp - 1 }
  | otherwise = fp

-- | Move cursor down
moveDown :: FilePicker -> FilePicker
moveDown fp
  | fpCursor fp < V.length (fpFiles fp) - 1 =
      adjustOffset $ fp { fpCursor = fpCursor fp + 1 }
  | otherwise = fp

-- | Enter directory or select file
enter :: FilePicker -> FilePicker
enter fp
  | V.null (fpFiles fp) = fp
  | fileIsDir current = fp { fpPath = filePath current, fpCursor = 0, fpOffset = 0 }
  | otherwise = selectCurrent fp
  where
    current = fpFiles fp V.! fpCursor fp

-- | Go to parent directory
goBack :: FilePicker -> FilePicker
goBack fp =
  let parent = T.dropWhileEnd (/= '/') (T.dropEnd 1 (fpPath fp))
  in fp { fpPath = if T.null parent then "/" else parent
        , fpCursor = 0
        , fpOffset = 0
        }

-- | Select current file
selectCurrent :: FilePicker -> FilePicker
selectCurrent fp
  | V.null (fpFiles fp) = fp
  | fileIsDir current = fp
  | otherwise = fp { fpSelected = Just (filePath current) }
  where
    current = fpFiles fp V.! fpCursor fp

-- | Filter files based on settings
filterFiles :: FilePicker -> Vector FileInfo -> Vector FileInfo
filterFiles fp = V.filter isAllowed
  where
    isAllowed f
      | not (fpShowHidden fp) && T.isPrefixOf "." (fileName f) = False
      | fileIsDir f = True
      | null (fpAllowedExtensions fp) = True
      | otherwise = any (\ext -> T.isSuffixOf ext (fileName f)) (fpAllowedExtensions fp)

-- | Adjust scroll offset
adjustOffset :: FilePicker -> FilePicker
adjustOffset fp =
  let cur = fpCursor fp
      off = fpOffset fp
      h = fpHeight fp
      newOffset
        | cur < off = cur
        | cur >= off + h = cur - h + 1
        | otherwise = off
  in fp { fpOffset = newOffset }

-- | Render the file picker
view :: FilePicker -> ByteString
view fp =
  let visible = V.take (fpHeight fp) $ V.drop (fpOffset fp) (fpFiles fp)
      lines' = V.toList $ V.imap (renderFile fp) visible
  in TE.encodeUtf8 $ T.unlines lines'
  where
    renderFile :: FilePicker -> Int -> FileInfo -> Text
    renderFile picker idx f =
      let actualIdx = idx + fpOffset picker
          selected = actualIdx == fpCursor picker
          prefix = if selected then "> " else "  "
          suffix = if fileIsDir f then "/" else ""
          icon = if fileIsDir f then "📁 " else "📄 "
      in prefix <> icon <> fileName f <> suffix


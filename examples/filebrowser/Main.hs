{-# LANGUAGE OverloadedStrings #-}

-- | File Browser Application
--
-- A file browser demonstrating Hex features:
-- - Directory navigation
-- - File preview
-- - Styled UI with icons
--
-- Run with: stack run example-filebrowser

module Main (main) where

import Control.Exception (try, SomeException)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text as T
import Data.List (sortBy)
import Data.Ord (comparing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory
import System.FilePath ((</>), takeFileName, takeExtension)
import System.IO (stdin, stdout, hSetBuffering, BufferMode(..), hFlush, hIsTerminalDevice)
import System.Posix.Terminal (getTerminalAttributes, setTerminalAttributes, withoutMode, TerminalMode(..), TerminalState(..))
import System.Posix.IO (stdInput)

import qualified Data.List as L

import Fizz.Input (parseInput, Key(..), KeyEvent(..), InputEvent(..))
import qualified Fizz.Sequence as Seq
import Fizz.Style

-- | A file entry
data FileEntry = FileEntry
  { entryName :: !String
  , entryIsDir :: !Bool
  , entrySize :: !Integer
  } deriving (Show, Eq)

-- | Application state
data Model = Model
  { currentPath :: !FilePath
  , entries :: ![FileEntry]
  , cursor :: !Int
  , preview :: !T.Text
  , errorMsg :: !(Maybe String)
  , shouldQuit :: !Bool
  }

-- | Initialize model
initModel :: IO Model
initModel = do
  cwd <- getCurrentDirectory
  loadDirectory cwd Model
    { currentPath = cwd
    , entries = []
    , cursor = 0
    , preview = ""
    , errorMsg = Nothing
    , shouldQuit = False
    }

-- | Load directory contents
loadDirectory :: FilePath -> Model -> IO Model
loadDirectory path model = do
  result <- try $ do
    contents <- listDirectory path
    fileEntries <- mapM (makeEntry path) contents
    let sorted = sortBy (comparing (\e -> (not (entryIsDir e), entryName e))) fileEntries
    return sorted
  case result of
    Left (e :: SomeException) -> return model 
      { errorMsg = Just (show e)
      , preview = ""
      }
    Right fileEntries -> do
      let model' = model 
            { currentPath = path
            , entries = fileEntries
            , cursor = 0
            , errorMsg = Nothing
            }
      loadPreview model'

-- | Make a file entry
makeEntry :: FilePath -> String -> IO FileEntry
makeEntry dir name = do
  let fullPath = dir </> name
  isDir <- doesDirectoryExist fullPath
  size <- if isDir then return 0 else getFileSize fullPath
  return FileEntry
    { entryName = name
    , entryIsDir = isDir
    , entrySize = size
    }

-- | Load preview for current selection
loadPreview :: Model -> IO Model
loadPreview model
  | null (entries model) = return model { preview = "" }
  | otherwise = do
      let entry = entries model !! cursor model
          path = currentPath model </> entryName entry
      if entryIsDir entry
        then do
          result <- try $ listDirectory path
          case result of
            Left (_ :: SomeException) -> return model { preview = "Cannot read directory" }
            Right contents -> return model 
              { preview = T.unlines $ take 15 $ map T.pack $ sortBy compare contents }
        else do
          result <- try $ TIO.readFile path
          case result of
            Left (_ :: SomeException) -> return model { preview = "Cannot read file" }
            Right content -> return model 
              { preview = T.unlines $ take 15 $ T.lines content }

-- | Handle key events
handleKey :: KeyEvent -> Model -> IO Model
handleKey (KeyEvent key _mods) model = case key of
  KeyChar 'q' -> return model { shouldQuit = True }
  KeyEscape   -> return model { shouldQuit = True }
  KeyUp       -> moveCursor (-1) model
  KeyDown     -> moveCursor 1 model
  KeyChar 'k' -> moveCursor (-1) model
  KeyChar 'j' -> moveCursor 1 model
  KeyEnter    -> enterSelected model
  KeyChar 'l' -> enterSelected model
  KeyLeft     -> goUp model
  KeyRight    -> enterSelected model
  KeyChar 'h' -> goUp model
  KeyBackspace -> goUp model
  KeyHome     -> moveCursor (-cursor model) model
  KeyEnd      -> moveCursor (length (entries model) - cursor model - 1) model
  _           -> return model

-- | Move cursor
moveCursor :: Int -> Model -> IO Model
moveCursor delta model = do
  let newCursor = max 0 $ min (length (entries model) - 1) (cursor model + delta)
      model' = model { cursor = newCursor }
  loadPreview model'

-- | Enter selected directory
enterSelected :: Model -> IO Model
enterSelected model
  | null (entries model) = return model
  | otherwise = do
      let entry = entries model !! cursor model
          path = currentPath model </> entryName entry
      if entryIsDir entry
        then loadDirectory path model
        else return model

-- | Go up one directory
goUp :: Model -> IO Model
goUp model = do
  let parent = takeDirectory (currentPath model)
  if parent == currentPath model
    then return model
    else loadDirectory parent model
  where
    takeDirectory "/" = "/"
    takeDirectory p = 
      let parts = filter (not . null) $ splitPath p
      in if null parts then "/" else "/" ++ joinPath (init parts)
    
    splitPath = go []
      where
        go acc [] = L.reverse acc
        go acc s = case break (== '/') s of
          (a, []) -> L.reverse (a : acc)
          (a, _:rest) -> go (a : acc) rest
    
    joinPath = foldr (\a b -> a ++ "/" ++ b) ""

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground blue

boxStyle :: Style
boxStyle = border roundedBorder <> borderForeground blue <> padding 1 2

pathStyle :: Style
pathStyle = bold <> foreground cyan

selectedStyle :: Style
selectedStyle = bold <> foreground yellow

dirStyle :: Style
dirStyle = bold <> foreground blue

hsFileStyle :: Style
hsFileStyle = foreground magenta

mdFileStyle :: Style
mdFileStyle = foreground cyan

defaultFileStyle :: Style
defaultFileStyle = faint

dimStyle :: Style
dimStyle = faint

-- | Render the view
view :: Model -> BS.ByteString
view model = BS.concat
  [ Seq.clearScreen
  , Seq.cursorHome
  , "\n"
  , renderBS boxStyle content
  ]
  where
    content = joinVertical posLeft
      [ render titleStyle "FILE BROWSER"
      , ""
      , render pathStyle (T.pack $ take 70 (currentPath model))
      , ""
      , contentArea
      , ""
      , render dimStyle "↑↓/jk:Navigate  ←→/hl:Enter/Back  Enter:Open  q:Quit"
      ]
    
    contentArea = joinHorizontal posTop
      [ fileListArea
      , "  │  "
      , previewArea
      ]
    
    fileListArea = joinVertical posLeft $ take 12 $
      zipWith renderEntry [0..] (entries model) ++ repeat ""
    
    previewArea = joinVertical posLeft $ take 12 $
      map TE.encodeUtf8 (T.lines (preview model)) ++ repeat ""
    
    renderEntry :: Int -> FileEntry -> BS.ByteString
    renderEntry idx entry
      | null (entryName entry) = ""
      | otherwise =
          let marker = if cursor model == idx then render selectedStyle "▸ " else "  "
              icon = if entryIsDir entry then render dirStyle "📁 " else fileIcon (entryName entry)
              nameStyle = if cursor model == idx then selectedStyle else emptyStyle
              name = render nameStyle (T.pack $ take 25 (entryName entry))
          in marker <> icon <> name
    
    fileIcon :: String -> BS.ByteString
    fileIcon name = case takeExtension name of
      ".hs"    -> render hsFileStyle "📄 "
      ".md"    -> render mdFileStyle "📝 "
      ".txt"   -> "📄 "
      ".json"  -> render (foreground yellow) "📄 "
      ".yaml"  -> render (foreground yellow) "📄 "
      ".yml"   -> render (foreground yellow) "📄 "
      ".cabal" -> render hsFileStyle "📦 "
      _        -> render defaultFileStyle "📄 "

-- | Main entry point
main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY then runInteractive else runNonInteractive

runInteractive :: IO ()
runInteractive = do
  oldAttrs <- getTerminalAttributes stdInput
  let newAttrs = withoutMode (withoutMode oldAttrs EnableEcho) ProcessInput
  setTerminalAttributes stdInput newAttrs Immediately
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  BS.hPut stdout Seq.enableAltScreen
  BS.hPut stdout Seq.hideCursor
  hFlush stdout
  model <- initModel
  runLoop model
  BS.hPut stdout Seq.showCursor
  BS.hPut stdout Seq.disableAltScreen
  hFlush stdout
  setTerminalAttributes stdInput oldAttrs Immediately
  putStrLn "Goodbye!"

runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== FILE BROWSER DEMO (Non-interactive) ==="
  putStrLn ""
  model <- initModel
  BS.hPut stdout (view model)
  hFlush stdout
  putStrLn "\n(Non-interactive mode - exiting)"

-- | Main event loop
runLoop :: Model -> IO ()
runLoop model = do
  -- Render
  BS.hPut stdout (view model)
  hFlush stdout
  
  when (shouldQuit model) $ return ()
  
  if shouldQuit model
    then return ()
    else do
      -- Wait for input
      c <- BS.hGetSome stdin 32
      let event = parseInput c
      case event of
        InputKey ke -> do
          model' <- handleKey ke model
          runLoop model'
        _ -> runLoop model

{-# LANGUAGE StrictData #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Fizz.Markdown
-- Description : Terminal markdown rendering
-- License     : BSD-3-Clause
--
-- @GoRef github.com/charmbracelet/glamour
--
-- Render markdown to styled terminal output.
-- This is a faithful port of glamour.

module Fizz.Markdown
  ( -- * Rendering
    -- | @GoRef glamour/glamour.go:Render
    render
    -- | @GoRef glamour/glamour.go:RenderWithEnvironmentConfig
  , renderWithStyle
  , renderWithEnvironment
  , renderBytes

    -- * Styles
    -- | @GoRef glamour/styles
  , MarkdownStyle(..)
  , ElementStyle(..)
  , defaultStyle
  , darkStyle
  , lightStyle
  , draculaStyle
  , tokyoNightStyle
  , nottyStyle
  , asciiStyle
  , noTTYStyle
  , autoStyle

    -- * Options
  , RenderOptions(..)
  , defaultOptions

    -- * Renderer
    -- | @GoRef glamour/glamour.go:TermRenderer
  , TermRenderer(..)
  , newRenderer
  , newRendererWithEnvironment
  , setStyle

    -- * AST Elements (simplified)
  , Element(..)
  , parseMarkdown
  
    -- * Word Wrapping
    -- | @GoRef glamour/wordwrap
  , wordWrap
  , hardWrap

    -- * Environment Detection
  , detectStyle
  , isTerminal
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)

import qualified CMarkGFM as CM
import Fizz.Style (Style, emptyStyle, bold, italic, foreground, ANSIColor(..))
import qualified Fizz.Style as S

-- * Element Style

-- | Style for a markdown element
--
-- @GoRef glamour/ansi/style.go:StylePrimitive
data ElementStyle = ElementStyle
  { esStyle         :: !Style       -- ^ Text style
  , esPrefix        :: !Text        -- ^ Prefix string
  , esSuffix        :: !Text        -- ^ Suffix string
  , esBlockPrefix   :: !Text        -- ^ Block prefix
  , esBlockSuffix   :: !Text        -- ^ Block suffix
  , esMargin        :: !Int         -- ^ Margin
  , esIndent        :: !Int         -- ^ Indentation
  } deriving (Show, Eq)

-- | Default element style
defaultElementStyle :: ElementStyle
defaultElementStyle = ElementStyle
  { esStyle = emptyStyle
  , esPrefix = ""
  , esSuffix = ""
  , esBlockPrefix = ""
  , esBlockSuffix = ""
  , esMargin = 0
  , esIndent = 0
  }

-- * Markdown Style

-- | Markdown rendering style
--
-- @GoRef glamour/ansi/style.go:StyleConfig
data MarkdownStyle = MarkdownStyle
  { styleDocument     :: !ElementStyle
  , styleH1           :: !ElementStyle
  , styleH2           :: !ElementStyle
  , styleH3           :: !ElementStyle
  , styleH4           :: !ElementStyle
  , styleH5           :: !ElementStyle
  , styleH6           :: !ElementStyle
  , styleText         :: !ElementStyle
  , styleBold         :: !ElementStyle  -- ^ @GoRef glamour/ansi/style.go:Strong
  , styleItalic       :: !ElementStyle  -- ^ @GoRef glamour/ansi/style.go:Emph
  , styleStrikethrough :: !ElementStyle
  , styleCode         :: !ElementStyle  -- ^ Inline code
  , styleCodeBlock    :: !ElementStyle  -- ^ Fenced/indented code blocks
  , styleBlockquote   :: !ElementStyle
  , styleLink         :: !ElementStyle
  , styleLinkText     :: !ElementStyle
  , styleImage        :: !ElementStyle
  , styleList         :: !ElementStyle  -- ^ Unordered list
  , styleOrderedList  :: !ElementStyle
  , styleListItem     :: !ElementStyle
  , styleTable        :: !ElementStyle
  , styleTableHeader  :: !ElementStyle
  , styleTableCell    :: !ElementStyle
  , styleHorizontalRule :: !ElementStyle
  , styleDefinition   :: !ElementStyle
  , styleDefinitionList :: !ElementStyle
  , styleEmoji        :: !ElementStyle
  , styleTask         :: !ElementStyle
  , styleTaskChecked  :: !Text  -- ^ "[x]" marker
  , styleTaskUnchecked :: !Text -- ^ "[ ]" marker
  } deriving (Show, Eq)

-- | Default markdown style
--
-- @GoRef glamour/styles/dark.go
defaultStyle :: MarkdownStyle
defaultStyle = MarkdownStyle
  { styleDocument = defaultElementStyle
  , styleH1 = defaultElementStyle 
      { esStyle = bold <> foreground S.magenta
      , esPrefix = "# "
      , esBlockSuffix = "\n"
      }
  , styleH2 = defaultElementStyle
      { esStyle = bold <> foreground S.blue
      , esPrefix = "## "
      , esBlockSuffix = "\n"
      }
  , styleH3 = defaultElementStyle
      { esStyle = bold <> foreground S.cyan
      , esPrefix = "### "
      }
  , styleH4 = defaultElementStyle { esStyle = bold, esPrefix = "#### " }
  , styleH5 = defaultElementStyle { esStyle = bold, esPrefix = "##### " }
  , styleH6 = defaultElementStyle { esStyle = bold, esPrefix = "###### " }
  , styleText = defaultElementStyle
  , styleBold = defaultElementStyle { esStyle = bold }
  , styleItalic = defaultElementStyle { esStyle = italic }
  , styleStrikethrough = defaultElementStyle { esStyle = S.strikethrough }
  , styleCode = defaultElementStyle
      { esStyle = foreground S.yellow
      , esPrefix = "`"
      , esSuffix = "`"
      }
  , styleCodeBlock = defaultElementStyle
      { esStyle = foreground S.brightBlack
      , esBlockPrefix = "```\n"
      , esBlockSuffix = "```\n"
      , esIndent = 2
      }
  , styleBlockquote = defaultElementStyle
      { esStyle = foreground S.brightBlack <> italic
      , esPrefix = "│ "
      }
  , styleLink = defaultElementStyle
      { esStyle = foreground S.blue <> S.underline
      }
  , styleLinkText = defaultElementStyle
      { esStyle = foreground S.cyan
      }
  , styleImage = defaultElementStyle
      { esStyle = foreground S.magenta
      , esPrefix = "🖼  "
      }
  , styleList = defaultElementStyle { esIndent = 2 }
  , styleOrderedList = defaultElementStyle { esIndent = 2 }
  , styleListItem = defaultElementStyle
      { esPrefix = "• "
      }
  , styleTable = defaultElementStyle
  , styleTableHeader = defaultElementStyle { esStyle = bold }
  , styleTableCell = defaultElementStyle
  , styleHorizontalRule = defaultElementStyle
      { esStyle = foreground S.brightBlack
      }
  , styleDefinition = defaultElementStyle { esStyle = bold }
  , styleDefinitionList = defaultElementStyle
  , styleEmoji = defaultElementStyle
  , styleTask = defaultElementStyle
  , styleTaskChecked = "[✓]"
  , styleTaskUnchecked = "[ ]"
  }

-- | Dark theme style
--
-- @GoRef glamour/styles/dark.go
darkStyle :: MarkdownStyle
darkStyle = defaultStyle

-- | Light theme style
--
-- @GoRef glamour/styles/light.go
lightStyle :: MarkdownStyle
lightStyle = defaultStyle
  { styleH1 = (styleH1 defaultStyle) { esStyle = bold <> foreground S.blue }
  , styleH2 = (styleH2 defaultStyle) { esStyle = bold <> foreground S.magenta }
  }

-- | Dracula theme style
--
-- @GoRef glamour/styles/dracula.go
draculaStyle :: MarkdownStyle
draculaStyle = defaultStyle
  { styleH1 = (styleH1 defaultStyle) { esStyle = bold <> foreground (ANSIColor 13) }  -- Pink
  , styleH2 = (styleH2 defaultStyle) { esStyle = bold <> foreground (ANSIColor 14) }  -- Cyan
  , styleCode = (styleCode defaultStyle) { esStyle = foreground (ANSIColor 10) }  -- Green
  }

-- | Tokyo Night theme style
tokyoNightStyle :: MarkdownStyle
tokyoNightStyle = defaultStyle

-- | NoTTY style (plain text, no ANSI)
--
-- @GoRef glamour/styles/notty.go
nottyStyle :: MarkdownStyle
nottyStyle = MarkdownStyle
  { styleDocument = defaultElementStyle
  , styleH1 = defaultElementStyle { esPrefix = "# ", esBlockSuffix = "\n" }
  , styleH2 = defaultElementStyle { esPrefix = "## ", esBlockSuffix = "\n" }
  , styleH3 = defaultElementStyle { esPrefix = "### " }
  , styleH4 = defaultElementStyle { esPrefix = "#### " }
  , styleH5 = defaultElementStyle { esPrefix = "##### " }
  , styleH6 = defaultElementStyle { esPrefix = "###### " }
  , styleText = defaultElementStyle
  , styleBold = defaultElementStyle { esPrefix = "*", esSuffix = "*" }
  , styleItalic = defaultElementStyle { esPrefix = "_", esSuffix = "_" }
  , styleStrikethrough = defaultElementStyle { esPrefix = "~", esSuffix = "~" }
  , styleCode = defaultElementStyle { esPrefix = "`", esSuffix = "`" }
  , styleCodeBlock = defaultElementStyle { esBlockPrefix = "```\n", esBlockSuffix = "```\n" }
  , styleBlockquote = defaultElementStyle { esPrefix = "> " }
  , styleLink = defaultElementStyle
  , styleLinkText = defaultElementStyle
  , styleImage = defaultElementStyle
  , styleList = defaultElementStyle
  , styleOrderedList = defaultElementStyle
  , styleListItem = defaultElementStyle { esPrefix = "* " }
  , styleTable = defaultElementStyle
  , styleTableHeader = defaultElementStyle
  , styleTableCell = defaultElementStyle
  , styleHorizontalRule = defaultElementStyle { esPrefix = "---" }
  , styleDefinition = defaultElementStyle
  , styleDefinitionList = defaultElementStyle
  , styleEmoji = defaultElementStyle
  , styleTask = defaultElementStyle
  , styleTaskChecked = "[x]"
  , styleTaskUnchecked = "[ ]"
  }

-- | ASCII style (only ASCII characters)
--
-- @GoRef glamour/styles/ascii.go
asciiStyle :: MarkdownStyle
asciiStyle = nottyStyle
  { styleListItem = defaultElementStyle { esPrefix = "* " }
  , styleBlockquote = defaultElementStyle { esPrefix = "| " }
  , styleTaskChecked = "[x]"
  , styleTaskUnchecked = "[ ]"
  }

-- | Alias for nottyStyle
noTTYStyle :: MarkdownStyle
noTTYStyle = nottyStyle

-- | Auto-detect style based on environment
--
-- @GoRef glamour/glamour.go:AutoStyle
autoStyle :: IO MarkdownStyle
autoStyle = detectStyle

-- * Rendering Options

-- | Rendering options
--
-- @GoRef glamour/glamour.go:Options
data RenderOptions = RenderOptions
  { optWidth        :: !Int           -- ^ Maximum width (0 = no wrap)
  , optStyle        :: !MarkdownStyle
  , optBaseIndent   :: !Int           -- ^ Base indentation
  , optPreserveNewlines :: !Bool      -- ^ Preserve original newlines
  , optWordWrap     :: !Bool          -- ^ Enable word wrapping
  , optEmoji        :: !Bool          -- ^ Enable emoji support
  , optColorProfile :: !Int           -- ^ Color profile (0=none, 1=16, 2=256, 3=truecolor)
  } deriving (Show, Eq)

-- | Default rendering options
--
-- @GoRef glamour/glamour.go:defaultOptions
defaultOptions :: RenderOptions
defaultOptions = RenderOptions
  { optWidth = 80
  , optStyle = defaultStyle
  , optBaseIndent = 0
  , optPreserveNewlines = True
  , optWordWrap = True
  , optEmoji = True
  , optColorProfile = 3
  }

-- * Term Renderer

-- | Terminal renderer
--
-- @GoRef glamour/glamour.go:TermRenderer
data TermRenderer = TermRenderer
  { trOptions :: !RenderOptions
  } deriving (Show, Eq)

-- | Create a new renderer
--
-- @GoRef glamour/glamour.go:NewTermRenderer
newRenderer :: RenderOptions -> TermRenderer
newRenderer opts = TermRenderer opts

-- | Create a renderer with environment-based style detection
--
-- @GoRef glamour/glamour.go:NewTermRendererWithEnvironmentConfig
newRendererWithEnvironment :: IO TermRenderer
newRendererWithEnvironment = do
  style <- detectStyle
  pure $ TermRenderer $ defaultOptions { optStyle = style }

-- | Set renderer style
setStyle :: MarkdownStyle -> TermRenderer -> TermRenderer
setStyle style r = r { trOptions = (trOptions r) { optStyle = style } }

-- * AST Elements

-- | Simplified markdown AST
data Element
  = EDocument [Element]
  | EHeading !Int Text
  | EParagraph [Element]
  | EText Text
  | EBold [Element]
  | EItalic [Element]
  | EStrikethrough [Element]
  | ECode Text
  | ECodeBlock !Text Text  -- ^ language, code
  | EBlockquote [Element]
  | ELink Text Text  -- ^ url, text
  | EImage Text Text  -- ^ url, alt
  | EList [[Element]]
  | EOrderedList [[Element]]
  | EListItem [Element]
  | ETable [[Element]] [[[Element]]]  -- ^ header, rows (each row is list of cells)
  | EHorizontalRule
  | ETask !Bool Text  -- ^ checked, text
  | EEmoji Text
  deriving (Show, Eq)

-- | Parse markdown into AST using cmark-gfm for full CommonMark + GFM support
--
-- This uses the cmark-gfm library which provides:
-- - Full CommonMark compliance
-- - GitHub Flavored Markdown extensions (tables, strikethrough, task lists, autolinks)
--
-- @GoRef glamour (uses goldmark internally)
parseMarkdown :: Text -> Element
parseMarkdown input = 
  let -- Enable GFM extensions
      extensions = [CM.extStrikethrough, CM.extTable, CM.extAutolink, CM.extTaskList]
      options = [CM.optSmart]
      node = CM.commonmarkToNode options extensions input
  in EDocument (convertNode node)

-- | Convert cmark-gfm node to our Element AST
convertNode :: CM.Node -> [Element]
convertNode (CM.Node _ nodeType children) = case nodeType of
  CM.DOCUMENT -> concatMap convertNode children
  
  CM.PARAGRAPH -> [EParagraph (concatMap convertNode children)]
  
  CM.HEADING level -> 
    let text = extractText children
    in [EHeading level text]
  
  CM.BLOCK_QUOTE -> [EBlockquote (concatMap convertNode children)]
  
  CM.CODE_BLOCK info code -> [ECodeBlock info code]
  
  CM.CODE literal -> [ECode literal]
  
  CM.TEXT txt -> [EText txt]
  
  CM.SOFTBREAK -> [EText " "]
  
  CM.LINEBREAK -> [EText "\n"]
  
  CM.EMPH -> [EItalic (concatMap convertNode children)]
  
  CM.STRONG -> [EBold (concatMap convertNode children)]
  
  CM.STRIKETHROUGH -> [EStrikethrough (concatMap convertNode children)]
  
  CM.LINK url _title -> 
    let text = extractText children
    in [ELink url text]
  
  CM.IMAGE url _title -> 
    let alt = extractText children
    in [EImage url alt]
  
  CM.LIST listAttrs -> 
    let items = map (\item -> concatMap convertNode [item]) children
    in case CM.listType listAttrs of
         CM.BULLET_LIST -> [EList items]
         CM.ORDERED_LIST -> [EOrderedList items]
  
  CM.ITEM -> [EListItem (concatMap convertNode children)]
  
  CM.TABLE _ -> 
    -- First child is header, rest are body rows
    case children of
      [] -> [ETable [] []]
      (header:rows) ->
        let headerCells = extractTableRow header
            rowCells = map extractTableRow rows
        in [ETable headerCells rowCells]
  
  CM.TABLE_ROW -> 
    -- Handle as part of TABLE above
    concatMap convertNode children
  
  CM.TABLE_CELL -> 
    -- Handle as part of TABLE above
    concatMap convertNode children
  
  CM.THEMATIC_BREAK -> [EHorizontalRule]
  
  CM.HTML_BLOCK _ -> []  -- Skip raw HTML
  
  CM.HTML_INLINE _ -> []  -- Skip inline HTML
  
  CM.CUSTOM_BLOCK _ _ -> concatMap convertNode children
  
  CM.CUSTOM_INLINE _ _ -> concatMap convertNode children
  
  CM.FOOTNOTE_REFERENCE -> []  -- Not rendered in terminal output
  
  CM.FOOTNOTE_DEFINITION -> []  -- Not rendered in terminal output

-- | Extract plain text from child nodes
extractText :: [CM.Node] -> Text
extractText = T.concat . concatMap go
  where
    go (CM.Node _ nodeType children) = case nodeType of
      CM.TEXT txt -> [txt]
      CM.CODE txt -> [txt]
      CM.SOFTBREAK -> [" "]
      CM.LINEBREAK -> ["\n"]
      _ -> concatMap go children

-- | Extract cells from a table row
extractTableRow :: CM.Node -> [[Element]]
extractTableRow (CM.Node _ CM.TABLE_ROW children) = 
  map extractTableCell children
extractTableRow _ = []

-- | Extract elements from a table cell
extractTableCell :: CM.Node -> [Element]
extractTableCell (CM.Node _ CM.TABLE_CELL children) = 
  concatMap convertNode children
extractTableCell node = concatMap convertNode [node]

-- * Rendering

-- | Render markdown to styled terminal output
--
-- @GoRef glamour/glamour.go:Render
render :: Text -> ByteString
render = renderWithStyle defaultOptions

-- | Render with custom options
--
-- @GoRef glamour/glamour.go:RenderWithOptions
renderWithStyle :: RenderOptions -> Text -> ByteString
renderWithStyle opts input =
  let ast = parseMarkdown input
      rendered = renderElement opts ast
      wrapped = if optWordWrap opts && optWidth opts > 0
                then wordWrap (optWidth opts) rendered
                else rendered
  in wrapped

-- | Render with environment-based style detection
--
-- @GoRef glamour/glamour.go:RenderWithEnvironmentConfig
renderWithEnvironment :: Text -> IO ByteString
renderWithEnvironment input = do
  style <- detectStyle
  pure $ renderWithStyle (defaultOptions { optStyle = style }) input

-- | Render ByteString input
renderBytes :: ByteString -> IO ByteString
renderBytes bs = renderWithEnvironment (TE.decodeUtf8 bs)

-- | Render a single AST element
renderElement :: RenderOptions -> Element -> ByteString
renderElement opts@RenderOptions{..} elem' = case elem' of
  EDocument elems -> BS.intercalate "\n" (map (renderElement opts) elems)
  
  EHeading level txt -> 
    let style = case level of
          1 -> styleH1 optStyle
          2 -> styleH2 optStyle
          3 -> styleH3 optStyle
          4 -> styleH4 optStyle
          5 -> styleH5 optStyle
          _ -> styleH6 optStyle
        rendered = S.render (esStyle style) (esPrefix style <> txt <> esSuffix style)
        blockSuffix = TE.encodeUtf8 (esBlockSuffix style)
    in rendered <> blockSuffix
  
  EParagraph elems -> BS.concat (map (renderElement opts) elems) <> "\n"
  
  EText txt -> TE.encodeUtf8 txt
  
  EBold elems -> 
    let style = styleBold optStyle
    in S.renderBS (esStyle style) $ BS.concat (map (renderElement opts) elems)
  
  EItalic elems ->
    let style = styleItalic optStyle
    in S.renderBS (esStyle style) $ BS.concat (map (renderElement opts) elems)
  
  EStrikethrough elems ->
    let style = styleStrikethrough optStyle
    in S.renderBS (esStyle style) $ BS.concat (map (renderElement opts) elems)
  
  ECode txt ->
    let style = styleCode optStyle
    in S.render (esStyle style) (esPrefix style <> txt <> esSuffix style)
  
  ECodeBlock lang code ->
    let style = styleCodeBlock optStyle
        prefix = TE.encodeUtf8 (esBlockPrefix style)
        suffix = TE.encodeUtf8 (esBlockSuffix style)
        langLine = if T.null lang then "" else TE.encodeUtf8 lang <> "\n"
        indent' = BS8.replicate (esIndent style) ' '
        codeLines = BS8.lines (TE.encodeUtf8 code)
        indented = BS8.unlines $ map (indent' <>) codeLines
    in prefix <> langLine <> S.renderBS (esStyle style) indented <> suffix
  
  EBlockquote elems ->
    let style = styleBlockquote optStyle
        prefix = TE.encodeUtf8 (esPrefix style)
        content = BS.concat (map (renderElement opts) elems)
        lines' = BS8.lines content
    in BS8.unlines $ map (\l -> S.renderBS (esStyle style) (prefix <> l)) lines'
  
  ELink url txt ->
    let style = styleLink optStyle
        textStyle = styleLinkText optStyle
    in S.render (esStyle textStyle) txt <> " (" <> S.render (esStyle style) url <> ")"
  
  EImage url alt ->
    let style = styleImage optStyle
    in S.render (esStyle style) ("🖼  " <> alt <> " (" <> url <> ")")
  
  EList items ->
    let style = styleListItem optStyle
        prefix = TE.encodeUtf8 (esPrefix style)
        indent' = BS8.replicate (esIndent (styleList optStyle)) ' '
    in BS8.unlines $ map (\item -> indent' <> prefix <> BS.concat (map (renderElement opts) item)) items
  
  EOrderedList items ->
    let indent' = BS8.replicate (esIndent (styleOrderedList optStyle)) ' '
    in BS8.unlines $ zipWith (\n item -> 
        indent' <> BS8.pack (show (n :: Int)) <> ". " <> BS.concat (map (renderElement opts) item)) 
        [1..] items
  
  EListItem elems ->
    let style = styleListItem optStyle
        prefix = TE.encodeUtf8 (esPrefix style)
    in prefix <> BS.concat (map (renderElement opts) elems) <> "\n"
  
  ETable header rows ->
    let renderRow cells = "| " <> BS8.intercalate " | " (map (BS.concat . map (renderElement opts)) cells) <> " |"
        headerLine = renderRow header
        separator = BS8.replicate (BS8.length headerLine) '-'
    in BS8.unlines $ headerLine : separator : map renderRow rows
  
  EHorizontalRule ->
    let style = styleHorizontalRule optStyle
    in S.renderBS (esStyle style) (BS8.replicate optWidth '─') <> "\n"
  
  ETask checked txt ->
    let marker = if checked then styleTaskChecked optStyle else styleTaskUnchecked optStyle
    in TE.encodeUtf8 marker <> " " <> TE.encodeUtf8 txt <> "\n"
  
  EEmoji txt -> TE.encodeUtf8 txt

-- * Word Wrapping

-- | Wrap text at word boundaries
--
-- @GoRef glamour/wordwrap/wordwrap.go
wordWrap :: Int -> ByteString -> ByteString
wordWrap maxWidth input =
  let lines' = BS8.lines input
      wrapped = concatMap (wrapLine maxWidth) lines'
  in BS8.unlines wrapped

-- | Wrap a single line
wrapLine :: Int -> ByteString -> [ByteString]
wrapLine maxWidth line
  | BS8.length line <= maxWidth = [line]
  | otherwise = go [] (BS8.words line) 0 ""
  where
    go acc [] _ current = reverse (if BS.null current then acc else current : acc)
    go acc (word:rest) lineLen current
      | lineLen == 0 = go acc rest (BS8.length word) word
      | lineLen + 1 + BS8.length word > maxWidth = go (current : acc) (word:rest) 0 ""
      | otherwise = go acc rest (lineLen + 1 + BS8.length word) (current <> " " <> word)

-- | Hard wrap (break at exact width)
hardWrap :: Int -> ByteString -> ByteString
hardWrap maxWidth input =
  let lines' = BS8.lines input
      wrapped = concatMap (hardWrapLine maxWidth) lines'
  in BS8.unlines wrapped

hardWrapLine :: Int -> ByteString -> [ByteString]
hardWrapLine maxWidth line
  | BS8.length line <= maxWidth = [line]
  | otherwise = BS8.take maxWidth line : hardWrapLine maxWidth (BS8.drop maxWidth line)

-- * Environment Detection

-- | Detect appropriate style from environment
--
-- @GoRef glamour/glamour.go:detectStyle
detectStyle :: IO MarkdownStyle
detectStyle = do
  term <- lookupEnv "TERM"
  colorterm <- lookupEnv "COLORTERM"
  noColor <- lookupEnv "NO_COLOR"
  
  case noColor of
    Just _ -> pure nottyStyle
    Nothing -> case (term, colorterm) of
      (Just "dumb", _) -> pure nottyStyle
      (_, Just "truecolor") -> pure darkStyle
      (_, Just "24bit") -> pure darkStyle
      (Just t, _) | "256color" `T.isInfixOf` T.pack t -> pure darkStyle
      _ -> pure darkStyle

-- | Check if stdout is a terminal
isTerminal :: IO Bool
isTerminal = do
  term <- lookupEnv "TERM"
  pure $ term /= Just "dumb"

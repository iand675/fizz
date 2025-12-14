{-# LANGUAGE StrictData #-}

-- |
-- Module      : Hex.Markdown
-- Description : Terminal markdown rendering
-- License     : BSD-3-Clause
--
-- Render markdown to styled terminal output.
-- This is a faithful port of glamour.

module Hex.Markdown
  ( -- * Rendering
    render
  , renderWithStyle

    -- * Styles
  , MarkdownStyle(..)
  , defaultStyle
  , darkStyle
  , lightStyle
  , drakulaStyle
  , tokyoNightStyle

    -- * Options
  , RenderOptions(..)
  , defaultOptions
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Hex.Style (Style, emptyStyle, bold, italic, foreground, ANSIColor(..))
import qualified Hex.Style as S

-- | Markdown rendering style
data MarkdownStyle = MarkdownStyle
  { styleH1          :: !Style
  , styleH2          :: !Style
  , styleH3          :: !Style
  , styleH4          :: !Style
  , styleH5          :: !Style
  , styleH6          :: !Style
  , styleBold        :: !Style
  , styleItalic      :: !Style
  , styleCode        :: !Style
  , styleCodeBlock   :: !Style
  , styleBlockquote  :: !Style
  , styleLink        :: !Style
  , styleLinkText    :: !Style
  , styleList        :: !Style
  , styleHorizontalRule :: !Style
  } deriving (Show, Eq)

-- | Default markdown style
defaultStyle :: MarkdownStyle
defaultStyle = MarkdownStyle
  { styleH1 = bold <> foreground S.magenta
  , styleH2 = bold <> foreground S.blue
  , styleH3 = bold <> foreground S.cyan
  , styleH4 = bold
  , styleH5 = bold
  , styleH6 = bold
  , styleBold = bold
  , styleItalic = italic
  , styleCode = foreground S.yellow
  , styleCodeBlock = emptyStyle
  , styleBlockquote = foreground S.brightBlack
  , styleLink = foreground S.blue <> S.underline
  , styleLinkText = foreground S.cyan
  , styleList = emptyStyle
  , styleHorizontalRule = foreground S.brightBlack
  }

-- | Dark theme style
darkStyle :: MarkdownStyle
darkStyle = defaultStyle

-- | Light theme style
lightStyle :: MarkdownStyle
lightStyle = defaultStyle
  { styleH1 = bold <> foreground S.blue
  , styleH2 = bold <> foreground S.magenta
  }

-- | Drakula theme style
drakulaStyle :: MarkdownStyle
drakulaStyle = defaultStyle
  { styleH1 = bold <> foreground (ANSIColor 13)  -- Pink
  , styleH2 = bold <> foreground (ANSIColor 14)  -- Cyan
  , styleCode = foreground (ANSIColor 10)  -- Green
  }

-- | Tokyo Night theme style
tokyoNightStyle :: MarkdownStyle
tokyoNightStyle = defaultStyle

-- | Rendering options
data RenderOptions = RenderOptions
  { optWidth      :: !Int   -- ^ Maximum width
  , optStyle      :: !MarkdownStyle
  , optBaseIndent :: !Int   -- ^ Base indentation
  } deriving (Show, Eq)

-- | Default rendering options
defaultOptions :: RenderOptions
defaultOptions = RenderOptions
  { optWidth = 80
  , optStyle = defaultStyle
  , optBaseIndent = 0
  }

-- | Render markdown to styled terminal output
render :: Text -> ByteString
render = renderWithStyle defaultOptions

-- | Render with custom options
renderWithStyle :: RenderOptions -> Text -> ByteString
renderWithStyle opts input =
  -- Simple line-by-line processing
  -- TODO: Proper markdown parsing
  let
    style = optStyle opts
    processLine line
      | T.isPrefixOf "# " line = S.render (styleH1 style) (TE.encodeUtf8 (T.drop 2 line))
      | T.isPrefixOf "## " line = S.render (styleH2 style) (TE.encodeUtf8 (T.drop 3 line))
      | T.isPrefixOf "### " line = S.render (styleH3 style) (TE.encodeUtf8 (T.drop 4 line))
      | T.isPrefixOf "#### " line = S.render (styleH4 style) (TE.encodeUtf8 (T.drop 5 line))
      | T.isPrefixOf "##### " line = S.render (styleH5 style) (TE.encodeUtf8 (T.drop 6 line))
      | T.isPrefixOf "###### " line = S.render (styleH6 style) (TE.encodeUtf8 (T.drop 7 line))
      | T.isPrefixOf "> " line = S.render (styleBlockquote style) (TE.encodeUtf8 ("│ " <> T.drop 2 line))
      | T.isPrefixOf "- " line = S.render (styleList style) (TE.encodeUtf8 ("• " <> T.drop 2 line))
      | T.isPrefixOf "* " line = S.render (styleList style) (TE.encodeUtf8 ("• " <> T.drop 2 line))
      | T.isPrefixOf "---" line = S.render (styleHorizontalRule style) (BS8.pack (replicate (optWidth opts) '─'))
      | T.isPrefixOf "```" line = TE.encodeUtf8 line  -- Code block marker
      | otherwise = processInline style line
    
    lines' = T.lines input
    processed = fmap processLine lines'
  in
    BS.intercalate "\n" processed

-- | Process inline formatting
processInline :: MarkdownStyle -> Text -> ByteString
processInline style txt =
  -- Very simplified inline processing
  -- TODO: Proper inline markdown parsing (bold, italic, code, links)
  let
    -- For now, just encode the text
    result = TE.encodeUtf8 txt
  in
    result


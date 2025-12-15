{-# LANGUAGE OverloadedStrings #-}

-- | hex-glow: A markdown reader for the terminal
--
-- Port of the glow CLI from Charmbracelet.

module Main (main) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Text.IO as TIO
import Options.Applicative
import System.IO (stdout)

import qualified Fizz.Markdown as MD
import Fizz.Sequence (enableAltScreen, disableAltScreen, hideCursor, showCursor, clearScreen, cursorHome)
import Fizz.Terminal (isTTY)

-- | Command line options
data Options = Options
  { cliFile   :: Maybe FilePath
  , cliPager  :: Bool
  , cliWidth  :: Maybe Int
  , cliStyle  :: String
  } deriving (Show, Eq)

optionsParser :: Parser Options
optionsParser = Options
  <$> optional (argument str (metavar "FILE" <> help "Markdown file to render"))
  <*> switch (long "pager" <> short 'p' <> help "Use pager mode")
  <*> optional (option auto (long "width" <> short 'w' <> metavar "WIDTH" <> help "Word wrap width"))
  <*> strOption (long "style" <> short 's' <> metavar "STYLE" <> value "auto" <> help "Style (auto, dark, light)")

main :: IO ()
main = do
  opts <- execParser $ info (optionsParser <**> helper)
    ( fullDesc
    <> progDesc "Render markdown in the terminal"
    <> header "hex-glow - a markdown reader" )
  
  -- Read input
  content <- case cliFile opts of
    Nothing -> TIO.getContents
    Just path -> TIO.readFile path
  
  -- Render
  let renderOpts = MD.defaultOptions
        { MD.optWidth = maybe 80 id (cliWidth opts)
        }
      rendered = MD.renderWithStyle renderOpts content
  
  -- Output
  isTerm <- isTTY stdout
  if cliPager opts && isTerm
    then pagerMode rendered
    else BS.hPut stdout rendered >> BS.hPut stdout "\n"

-- | Display content in pager mode
pagerMode :: ByteString -> IO ()
pagerMode content = do
  BS.hPut stdout enableAltScreen
  BS.hPut stdout hideCursor
  BS.hPut stdout clearScreen
  BS.hPut stdout cursorHome
  BS.hPut stdout content
  
  -- Wait for input (simplified - just wait for any key)
  _ <- getChar
  
  BS.hPut stdout showCursor
  BS.hPut stdout disableAltScreen

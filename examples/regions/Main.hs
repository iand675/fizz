{-# LANGUAGE OverloadedStrings #-}

-- | Concurrent Regions Demo
--
-- Demonstrates the Hex.Regions module for managing multiple
-- independently-updating regions of the terminal.
--
-- This example shows:
-- - Creating a layout with fixed and flexible regions
-- - Updating regions concurrently from different threads
-- - Scroll support in regions
--
-- Run with: stack run example-regions

module Main (main) where

import Control.Concurrent (forkIO, threadDelay, MVar, newEmptyMVar, putMVar, tryTakeMVar)
import Control.Monad (forever, forM_, when)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import System.IO (hFlush, stdout, stdin, hIsTerminalDevice)
import Text.Printf (printf)

import qualified Fizz.Sequence as Seq
import Fizz.Style

main :: IO ()
main = do
  isTTY <- hIsTerminalDevice stdin
  if isTTY
    then runInteractive
    else runNonInteractive

-- | Run in interactive mode (with TTY) - runs until Ctrl+C
runInteractive :: IO ()
runInteractive = do
  putStrLn "Concurrent Regions Demo"
  putStrLn "========================"
  putStrLn ""
  putStrLn "This demo shows multiple regions updating independently."
  putStrLn "Press Ctrl+C to exit."
  putStrLn ""
  threadDelay 2000000  -- 2 seconds to read
  
  withLayoutDemo Nothing

-- | Run in non-interactive mode (no TTY) - runs for a few seconds then exits
runNonInteractive :: IO ()
runNonInteractive = do
  putStrLn "=== CONCURRENT REGIONS DEMO (Non-interactive) ==="
  putStrLn ""
  putStrLn "Running for 3 seconds to demonstrate concurrent updates..."
  putStrLn ""
  threadDelay 500000  -- Brief pause
  
  -- Run for 3 seconds only
  withLayoutDemo (Just 3000000)
  
  putStrLn "\ESC[18;1H\n(Non-interactive mode - exiting)"

-- | Styles for the regions
clockBoxStyle :: Style
clockBoxStyle = background blue <> foreground white

counterBoxStyle :: Style
counterBoxStyle = background green <> foreground black

progressBoxStyle :: Style
progressBoxStyle = background magenta <> foreground white

logBoxStyle :: Style
logBoxStyle = background yellow <> foreground black

withLayoutDemo :: Maybe Int -> IO ()
withLayoutDemo maybeDuration = do
  -- Create a simple demo with regions updating at different rates
  
  -- Region 1: Clock (updates every second)
  -- Region 2: Counter (updates every 100ms)
  -- Region 3: Progress bar (updates every 50ms)
  -- Region 4: Log messages (updates every 500ms)
  
  BS.hPut stdout Seq.clearScreen
  BS.hPut stdout Seq.cursorHome
  hFlush stdout
  
  -- Start updater threads
  stop <- newEmptyMVar
  _ <- forkIO (clockUpdater stop)
  _ <- forkIO (counterUpdater stop)
  _ <- forkIO (progressUpdater stop)
  _ <- forkIO (logUpdater stop)
  
  -- Keep main thread alive
  case maybeDuration of
    Nothing -> forever $ threadDelay 1000000  -- Run forever
    Just duration -> do
      threadDelay duration
      putMVar stop ()  -- Signal threads to stop

-- | Updates a "clock" display
clockUpdater :: MVar () -> IO ()
clockUpdater stop = go
  where
    go = do
      stopped <- tryTakeMVar stop
      case stopped of
        Just () -> putMVar stop ()  -- Put it back for other threads
        Nothing -> do
          runOnce
          threadDelay 1000000  -- 1 second
          go
    
    runOnce = do
      time <- getCurrentTime
      let timeStr = formatTime defaultTimeLocale "%H:%M:%S" time
          boxContent = joinVertical posLeft
            [ "       CURRENT TIME       "
            , "         " <> BS8.pack timeStr <> "         "
            ]
      
      -- Move to position and print
      putStr "\ESC[2;2H"  -- Row 2, Col 2
      BS.hPut stdout $ render (clockBoxStyle <> border roundedBorder) boxContent
      hFlush stdout

-- | Updates a counter display
counterUpdater :: MVar () -> IO ()
counterUpdater stop = go (0 :: Int)
  where
    go :: Int -> IO ()
    go n = do
      stopped <- tryTakeMVar stop
      case stopped of
        Just () -> putMVar stop ()
        Nothing -> do
          let boxContent = joinVertical posLeft
                [ "        COUNTER           "
                , "         " <> BS8.pack (printf "%06d" n) <> "         "
                ]
          
          putStr "\ESC[2;35H"  -- Row 2, Col 35
          BS.hPut stdout $ render (counterBoxStyle <> border roundedBorder) boxContent
          hFlush stdout
          
          threadDelay 100000  -- 100ms
          go (n + 1)

-- | Updates a progress bar
progressUpdater :: MVar () -> IO ()
progressUpdater stop = go 0
  where
    go :: Int -> IO ()
    go p = do
      stopped <- tryTakeMVar stop
      case stopped of
        Just () -> putMVar stop ()
        Nothing -> do
          let progress = p `mod` 101
              barWidth = 24 :: Int
              filled = (progress * barWidth) `div` 100
              remaining = barWidth - filled
              bar = BS8.pack $ replicate filled '█' ++ replicate remaining '░'
              boxContent = joinVertical posLeft
                [ "       PROGRESS BAR       "
                , " " <> bar <> " "
                , "         " <> BS8.pack (printf "%3d" progress) <> " %           "
                ]
          
          putStr "\ESC[8;2H"  -- Row 8, Col 2
          BS.hPut stdout $ render (progressBoxStyle <> border roundedBorder) boxContent
          hFlush stdout
          
          threadDelay 50000  -- 50ms
          go (p + 1)

-- | Updates a log message display
logUpdater :: MVar () -> IO ()
logUpdater stop = go (0 :: Int) []
  where
    messages :: [BS.ByteString]
    messages = 
      [ "System initialized..."
      , "Loading configuration..."
      , "Connecting to server..."
      , "Fetching data..."
      , "Processing results..."
      , "Updating cache..."
      , "Syncing state..."
      , "Optimizing queries..."
      , "Refreshing view..."
      , "Operation complete!"
      ]
    
    go :: Int -> [BS.ByteString] -> IO ()
    go n logs = do
      stopped <- tryTakeMVar stop
      case stopped of
        Just () -> putMVar stop ()
        Nothing -> do
          let msgIdx = n `mod` length messages
              newLog = messages !! msgIdx
              allLogs = take 5 (newLog : logs)  -- Keep last 5 messages
              
              logLines = map (\msg -> " " <> BS8.take 24 (msg <> BS8.replicate 24 ' ') <> " ") allLogs
              emptyLines = replicate (5 - length allLogs) (BS8.replicate 26 ' ')
              
              boxContent = joinVertical posLeft $
                [ "       LOG MESSAGES       " ] ++
                logLines ++
                emptyLines
          
          putStr "\ESC[8;35H"  -- Row 8, Col 35
          BS.hPut stdout $ render (logBoxStyle <> border roundedBorder) boxContent
          hFlush stdout
          
          threadDelay 500000  -- 500ms
          go (n + 1) allLogs

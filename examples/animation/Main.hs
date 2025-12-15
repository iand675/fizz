{-# LANGUAGE OverloadedStrings #-}

-- | Animation Demo
--
-- Demonstrates the Hex.Anim module for spring physics
-- and easing functions.
--
-- This example shows:
-- - Spring animations with different stiffness/damping
-- - Various easing functions
-- - Smooth value interpolation
--
-- Run with: stack run example-animation

module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import System.IO (hFlush, stdout)
import Text.Printf (printf)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8

import Fizz.Anim
import Fizz.Style
import qualified Fizz.Sequence as Seq

-- | Styles
titleStyle :: Style
titleStyle = bold <> foreground yellow

sectionStyle :: Style
sectionStyle = foreground yellow

successStyle :: Style
successStyle = foreground green

barFilledStyle :: Style
barFilledStyle = foreground cyan

barEmptyStyle :: Style
barEmptyStyle = faint

main :: IO ()
main = do
  BS.hPut stdout Seq.clearScreen
  BS.hPut stdout Seq.cursorHome
  BS.hPut stdout $ render (border roundedBorder <> borderForeground yellow <> padding 1 2) $
    joinVertical posLeft
      [ render titleStyle "HEX ANIMATION DEMO"
      , ""
      , render sectionStyle "▶ Spring Animation Demo"
      , "  Showing springs with different stiffness/damping..."
      ]
  hFlush stdout
  putStrLn ""
  
  springDemo
  
  putStrLn ""
  BS.hPut stdout $ render sectionStyle "▶ Easing Functions Demo"
  hFlush stdout
  putStrLn ""
  putStrLn "  Showing various easing curves..."
  putStrLn ""
  
  easingDemo
  
  putStrLn ""
  BS.hPut stdout $ render successStyle "✓ Demo complete!"
  hFlush stdout
  putStrLn ""

-- | Demonstrate spring animations
springDemo :: IO ()
springDemo = do
  -- Create three springs with different characteristics
  let spring1 = setTarget 40.0 $ newSpring 0.0 1.0   -- Stiff spring
      spring2 = setTarget 40.0 $ newSpring 0.0 0.5   -- Medium spring
      spring3 = setTarget 40.0 $ newSpring 0.0 0.2   -- Soft spring
      
      dt = 0.016  -- 16ms timestep (60 FPS)
  
  putStrLn "  Stiff (1.0):   Medium (0.5):  Soft (0.2):"
  
  animateSprings spring1 spring2 spring3 dt 120  -- ~2 seconds

-- | Animate three springs simultaneously
animateSprings :: Spring -> Spring -> Spring -> Double -> Int -> IO ()
animateSprings s1 s2 s3 dt frames
  | frames <= 0 = putStrLn ""
  | otherwise = do
      let (v1, s1') = step dt s1
          (v2, s2') = step dt s2
          (v3, s3') = step dt s3
          
          -- Create visual bars
          bar1 = renderBar v1 40
          bar2 = renderBar v2 40
          bar3 = renderBar v3 40
      
      putStr "\r  "
      BS.hPut stdout bar1
      putStr " "
      BS.hPut stdout bar2
      putStr " "
      BS.hPut stdout bar3
      hFlush stdout
      
      threadDelay 16000  -- 16ms
      animateSprings s1' s2' s3' dt (frames - 1)

-- | Render a value as a progress bar
renderBar :: Double -> Double -> BS.ByteString
renderBar value maxVal = 
  let barWidth = 12
      filled = round ((value / maxVal) * fromIntegral barWidth) :: Int
      empty = barWidth - min barWidth (max 0 filled)
      filledPart = render barFilledStyle $ BS8.pack $ replicate (min barWidth (max 0 filled)) '█'
      emptyPart = render barEmptyStyle $ BS8.pack $ replicate empty '░'
  in "[" <> filledPart <> emptyPart <> "]"

-- | Demonstrate various easing functions
easingDemo :: IO ()
easingDemo = do
  let easings = 
        [ ("Linear      ", linear)
        , ("Ease In     ", easeInQuad)
        , ("Ease Out    ", easeOutQuad)
        , ("Ease InOut  ", easeInOutQuad)
        , ("Ease InCubic", easeInCubic)
        , ("Ease OutCube", easeOutCubic)
        , ("Ease InExpo ", easeInExpo)
        , ("Ease OutExpo", easeOutExpo)
        , ("Ease InBack ", easeInBack)
        , ("Ease OutBack", easeOutBack)
        , ("Bounce Out  ", easeOutBounce)
        , ("Elastic Out ", easeOutElastic)
        ]
  
  forM_ easings $ \(name, easing) -> do
    animateEasing name easing
    threadDelay 100000  -- 100ms pause between each

-- | Animate a single easing function
animateEasing :: String -> Easing -> IO ()
animateEasing name easing = do
  putStr $ "  " ++ name ++ ": "
  
  -- Animate over 30 frames
  forM_ [0..30] $ \i -> do
    let t = fromIntegral i / 30.0
        value = easing t
        bar = renderEasingBar value
    
    putStr $ "\r  " ++ name ++ ": "
    BS.hPut stdout bar
    putStr $ " " ++ printf "%5.2f" value
    hFlush stdout
    threadDelay 20000  -- 20ms per frame
  
  putStrLn ""

-- | Render easing value as visual bar
renderEasingBar :: Double -> BS.ByteString
renderEasingBar value =
  let barWidth = 30
      -- Clamp value to 0-1 range for display (some easings overshoot)
      clamped = max 0 (min 1.2 value)
      filled = round (clamped * fromIntegral barWidth) :: Int
      filledPart = render barFilledStyle $ BS8.pack $ replicate (min barWidth filled) '▓'
      emptyPart = render barEmptyStyle $ BS8.pack $ replicate (barWidth - min barWidth filled) '░'
  in "[" <> filledPart <> emptyPart <> "]"

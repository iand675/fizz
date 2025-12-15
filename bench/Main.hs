{-# LANGUAGE OverloadedStrings #-}

-- | Hex benchmark suite
--
-- Performance benchmarks for hot paths per Constitution Principle 6.

module Main (main) where

import Test.Tasty.Bench
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS

import Fizz.Sequence
import Fizz.Style
import Fizz.Anim
import qualified Fizz.Bubbles.Spinner as Spinner
import qualified Fizz.Bubbles.Progress as Progress
import qualified Fizz.Markdown as MD

main :: IO ()
main = defaultMain
  [ bgroup "Hex.Sequence"
    [ bench "csi simple" $ nf csi "2J"
    , bench "sgr simple" $ nf sgr "1"
    , bench "cursorPosition" $ nf (uncurry cursorPosition) (10, 20)
    , bench "cursorUp 100" $ nf cursorUp 100
    ]
  
  , bgroup "Hex.Style"
    [ bench "emptyStyle render" $ nf (render emptyStyle) "hello world"
    , bench "bold render" $ nf (render bold) "hello world"
    , bench "foreground ANSI" $ nf (render (foreground red)) "hello world"
    , bench "foreground 256" $ nf (render (foreground (ANSI256Color 208))) "hello world"
    , bench "foreground RGB" $ nf (render (foreground (RGBColor 255 128 64))) "hello world"
    , bench "combined style" $ nf (render (bold <> foreground red <> background blue)) "hello world"
    , bench "render 1KB content" $ nf (render bold) (BS.replicate 1024 65)
    ]
  
  , bgroup "Hex.Anim"
    [ bench "spring step" $ nf (step 0.016) (setTarget 100 (newSpring 170 26))
    , bench "spring 60 steps" $ nf (stepN 60) (setTarget 100 (newSpring 170 26))
    , bench "easeInOutQuad" $ nf easeInOutQuad 0.5
    , bench "easeOutBounce" $ nf easeOutBounce 0.5
    , bench "lerp" $ nf (lerp 0 100) 0.5
    ]
  
  , bgroup "Hex.Bubbles.Spinner"
    [ bench "view" $ nf Spinner.view (Spinner.newSpinner Spinner.dots)
    , bench "update Tick" $ nf (Spinner.update Spinner.Tick) (Spinner.newSpinner Spinner.dots)
    ]
  
  , bgroup "Hex.Bubbles.Progress"
    [ bench "view 80 width" $ nf Progress.view (Progress.setPercent 0.5 (Progress.newProgress 80))
    , bench "setPercent" $ nf (Progress.setPercent 0.75) (Progress.newProgress 80)
    ]
  
  , bgroup "Hex.Markdown"
    [ bench "render simple" $ nf MD.render "# Hello\n\nThis is a test."
    , bench "render with formatting" $ nf MD.render 
        "# Title\n\n## Section\n\n- Item 1\n- Item 2\n\n> Quote\n\n---\n"
    ]
  ]

-- | Step a spring N times
stepN :: Int -> Spring -> Spring
stepN n s0 = go n s0
  where
    go 0 s = s
    go i s = let (_, s') = step 0.016 s in go (i - 1) s'

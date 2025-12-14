{-# LANGUAGE OverloadedStrings #-}

-- | Hex test suite
-- 
-- Tests are organized by module, with each test referencing the original
-- Go test file and line number for test correspondence tracking (P4).

module Main (main) where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.Hedgehog
import Hedgehog
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Word (Word8)

import Hex.Sequence
import Hex.Style
import Hex.Anim
import Hex.Input
import qualified Hex.Bubbles.Spinner as Spinner
import qualified Hex.Bubbles.Progress as Progress

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Hex"
  [ sequenceTests
  , styleTests
  , animTests
  , inputTests
  , spinnerTests
  , progressTests
  ]

-- -----------------------------------------------------------------------------
-- Hex.Sequence tests
-- Reference: lipgloss/sequence_test.go
-- -----------------------------------------------------------------------------

sequenceTests :: TestTree
sequenceTests = testGroup "Hex.Sequence"
  [ testCase "CSI sequence format" $
      -- Reference: lipgloss/ansi.go:14 (CSI format)
      csi "2J" @?= "\ESC[2J"
  
  , testCase "SGR sequence format" $
      -- Reference: lipgloss/ansi.go:20 (SGR format)
      sgr "1" @?= "\ESC[1m"
  
  , testCase "cursorUp produces correct sequence" $
      -- Reference: bubbletea/cursor.go
      cursorUp 5 @?= "\ESC[5A"
  
  , testCase "cursorDown produces correct sequence" $
      cursorDown 3 @?= "\ESC[3B"
  
  , testCase "cursorPosition produces correct sequence" $
      -- Row 10, Column 20
      cursorPosition 10 20 @?= "\ESC[10;20H"
  
  , testCase "clearScreen produces correct sequence" $
      clearScreen @?= "\ESC[2J"
  
  , testCase "hideCursor produces correct sequence" $
      hideCursor @?= "\ESC[?25l"
  
  , testCase "showCursor produces correct sequence" $
      showCursor @?= "\ESC[?25h"
  
  , testCase "enableAltScreen produces correct sequence" $
      enableAltScreen @?= "\ESC[?1049h"
  
  , testCase "disableAltScreen produces correct sequence" $
      disableAltScreen @?= "\ESC[?1049l"
  
  , testProperty "cursorUp with positive n" $ property $ do
      n <- forAll $ Gen.int (Range.linear 1 100)
      let s = cursorUp n
      -- Must start with CSI and end with 'A'
      Hedgehog.assert $ BS.isPrefixOf "\ESC[" s
      Hedgehog.assert $ BS.isSuffixOf "A" s
  ]

-- -----------------------------------------------------------------------------
-- Hex.Style tests
-- Reference: lipgloss/style_test.go
-- -----------------------------------------------------------------------------

styleTests :: TestTree
styleTests = testGroup "Hex.Style"
  [ testCase "emptyStyle renders without changes" $
      -- Reference: lipgloss/style_test.go:TestStyleRender
      render emptyStyle "hello" @?= "hello"
  
  , testCase "bold style wraps with SGR 1" $
      -- Reference: lipgloss/style.go (bold = SGR 1)
      let result = render bold "test"
      in do
        assertBool "Bold on" $ BS.isInfixOf "\ESC[1m" result
        assertBool "Reset" $ BS.isInfixOf "\ESC[0m" result
  
  , testCase "foreground color applies SGR 30-37" $
      -- Reference: lipgloss/color.go (ANSI colors)
      let result = render (foreground red) "test"
      in assertBool "Red foreground" $ BS.isInfixOf "\ESC[31m" result
  
  , testCase "background color applies SGR 40-47" $
      let result = render (background blue) "test"
      in assertBool "Blue background" $ BS.isInfixOf "\ESC[44m" result
  
  , testCase "styles compose via Semigroup" $
      -- Reference: lipgloss/style.go (style composition)
      let style = bold <> foreground red
          result = render style "test"
      in do
        assertBool "Bold" $ BS.isInfixOf "\ESC[1m" result
        assertBool "Red" $ BS.isInfixOf "\ESC[31m" result
  
  , testCase "256-color foreground" $
      let result = render (foreground (ANSI256Color 208)) "test"
      in assertBool "256-color" $ BS.isInfixOf "\ESC[38;5;208m" result
  
  , testCase "RGB foreground (true color)" $
      let result = render (foreground (RGBColor 255 128 64)) "test"
      in assertBool "RGB color" $ BS.isInfixOf "\ESC[38;2;255;128;64m" result
  
  , testProperty "ANSIColor values 0-7 produce SGR 30-37" $ property $ do
      c <- forAll $ Gen.word8 (Range.linear 0 7)
      let result = toSGRForeground (ANSIColor c)
          expected = "\ESC[" <> BS8.pack (show (30 + c)) <> "m"
      result === expected
  
  , testProperty "ANSIColor values 8-15 produce SGR 90-97" $ property $ do
      c <- forAll $ Gen.word8 (Range.linear 8 15)
      let result = toSGRForeground (ANSIColor c)
          expected = "\ESC[" <> BS8.pack (show (90 + c - 8)) <> "m"
      result === expected
  ]

-- -----------------------------------------------------------------------------
-- Hex.Anim tests
-- Reference: harmonica/spring_test.go
-- -----------------------------------------------------------------------------

animTests :: TestTree
animTests = testGroup "Hex.Anim"
  [ testCase "newSpring initializes at zero" $
      -- Reference: harmonica/spring.go:NewSpring
      let s = newSpring 1.0 0.5
      in do
        springValue s @?= 0
        springTarget s @?= 0
        springVelocity s @?= 0
  
  , testCase "setTarget changes target value" $
      let s = setTarget 10.0 (newSpring 1.0 0.5)
      in springTarget s @?= 10.0
  
  , testCase "step moves value toward target" $
      -- Reference: harmonica/spring_test.go:TestSpringStep
      let s0 = setTarget 100.0 (newSpring 170.0 26.0)
          (v1, _s1) = step 0.016 s0
      in do
        -- Value should have moved from 0 toward 100
        assertBool "Value > 0" $ v1 > 0
        assertBool "Value < 100" $ v1 < 100
  
  , testCase "linear easing is identity" $
      -- Reference: harmonica/ease.go
      do
        linear 0.0 @?= 0.0
        linear 0.5 @?= 0.5
        linear 1.0 @?= 1.0
  
  , testCase "easeInQuad at boundaries" $
      do
        easeInQuad 0.0 @?= 0.0
        easeInQuad 1.0 @?= 1.0
  
  , testCase "easeOutQuad at boundaries" $
      do
        easeOutQuad 0.0 @?= 0.0
        easeOutQuad 1.0 @?= 1.0
  
  , testProperty "all easing functions map [0,1] to [0,1] at boundaries" $ property $ do
      let easings = [linear, easeInQuad, easeOutQuad, easeInOutQuad,
                     easeInCubic, easeOutCubic, easeInOutCubic]
      forM_ easings $ \ease -> do
        ease 0.0 === 0.0
        ease 1.0 === 1.0
  
  , testCase "lerp interpolates correctly" $
      do
        lerp 0 100 0.0 @?= 0.0
        lerp 0 100 0.5 @?= 50.0
        lerp 0 100 1.0 @?= 100.0
  
  , testProperty "lerp at t=0 returns start, at t=1 returns end" $ property $ do
      start <- forAll $ Gen.double (Range.linearFrac (-1000) 1000)
      end <- forAll $ Gen.double (Range.linearFrac (-1000) 1000)
      lerp start end 0.0 === start
      -- Note: t=1 may have floating-point precision issues, so we check approximate equality
      let result = lerp start end 1.0
      Hedgehog.assert $ abs (result - end) < 1e-10
  ]

-- -----------------------------------------------------------------------------
-- Hex.Input tests
-- Reference: bubbletea/key.go, bubbletea/key_test.go
-- -----------------------------------------------------------------------------

inputTests :: TestTree
inputTests = testGroup "Hex.Input"
  [ testCase "single printable character" $
      -- Reference: bubbletea/key_test.go
      case parseInput "a" of
        InputKey (KeyEvent (KeyChar 'a') _) -> pure ()
        other -> assertFailure $ "Expected KeyChar 'a', got " <> show other
  
  , testCase "escape key" $
      case parseInput "\ESC" of
        InputKey (KeyEvent KeyEscape _) -> pure ()
        other -> assertFailure $ "Expected KeyEscape, got " <> show other
  
  , testCase "enter key" $
      case parseInput "\r" of
        InputKey (KeyEvent KeyEnter _) -> pure ()
        other -> assertFailure $ "Expected KeyEnter, got " <> show other
  
  , testCase "arrow up sequence" $
      case parseInput "\ESC[A" of
        InputKey (KeyEvent KeyUp _) -> pure ()
        other -> assertFailure $ "Expected KeyUp, got " <> show other
  
  , testCase "arrow down sequence" $
      case parseInput "\ESC[B" of
        InputKey (KeyEvent KeyDown _) -> pure ()
        other -> assertFailure $ "Expected KeyDown, got " <> show other
  
  , testCase "arrow right sequence" $
      case parseInput "\ESC[C" of
        InputKey (KeyEvent KeyRight _) -> pure ()
        other -> assertFailure $ "Expected KeyRight, got " <> show other
  
  , testCase "arrow left sequence" $
      case parseInput "\ESC[D" of
        InputKey (KeyEvent KeyLeft _) -> pure ()
        other -> assertFailure $ "Expected KeyLeft, got " <> show other
  
  , testCase "home key sequence" $
      case parseInput "\ESC[H" of
        InputKey (KeyEvent KeyHome _) -> pure ()
        other -> assertFailure $ "Expected KeyHome, got " <> show other
  
  , testCase "end key sequence" $
      case parseInput "\ESC[F" of
        InputKey (KeyEvent KeyEnd _) -> pure ()
        other -> assertFailure $ "Expected KeyEnd, got " <> show other
  
  , testCase "F1 key (SS3 P)" $
      case parseInput "\ESCOP" of
        InputKey (KeyEvent (KeyF 1) _) -> pure ()
        other -> assertFailure $ "Expected F1, got " <> show other
  ]

-- -----------------------------------------------------------------------------
-- Hex.Bubbles.Spinner tests
-- Reference: bubbles/spinner/spinner_test.go
-- -----------------------------------------------------------------------------

spinnerTests :: TestTree
spinnerTests = testGroup "Hex.Bubbles.Spinner"
  [ testCase "newSpinner starts at frame 0" $
      -- Reference: bubbles/spinner/spinner.go:New
      let s = Spinner.newSpinner Spinner.dots
      in Spinner.spinnerFrame s @?= 0
  
  , testCase "update Tick advances frame" $
      let s0 = Spinner.newSpinner Spinner.dots
          s1 = Spinner.update Spinner.Tick s0
      in Spinner.spinnerFrame s1 @?= 1
  
  , testCase "frame wraps around" $
      let s0 = Spinner.newSpinner Spinner.line  -- 4 frames
          advance n s = iterate (Spinner.update Spinner.Tick) s !! n
          s4 = advance 4 s0
      in Spinner.spinnerFrame s4 @?= 0  -- Wrapped back to 0
  
  , testCase "view returns current frame" $
      let s = Spinner.newSpinner Spinner.dots
      in Spinner.view s @?= "⣾"  -- First frame of dots
  
  , testProperty "frame is always valid index" $ property $ do
      ticks <- forAll $ Gen.int (Range.linear 0 1000)
      let s0 = Spinner.newSpinner Spinner.dots
          sN = iterate (Spinner.update Spinner.Tick) s0 !! ticks
          frameCount = 8  -- dots has 8 frames
      Hedgehog.assert $ Spinner.spinnerFrame sN >= 0
      Hedgehog.assert $ Spinner.spinnerFrame sN < frameCount
  ]

-- -----------------------------------------------------------------------------
-- Hex.Bubbles.Progress tests
-- Reference: bubbles/progress/progress_test.go
-- -----------------------------------------------------------------------------

progressTests :: TestTree
progressTests = testGroup "Hex.Bubbles.Progress"
  [ testCase "newProgress starts at 0%" $
      -- Reference: bubbles/progress/progress.go:New
      let p = Progress.newProgress 20
      in Progress.percent p @?= 0.0
  
  , testCase "setPercent clamps to [0, 1]" $
      let p = Progress.newProgress 20
      in do
        Progress.percent (Progress.setPercent (-0.5) p) @?= 0.0
        Progress.percent (Progress.setPercent 1.5 p) @?= 1.0
        Progress.percent (Progress.setPercent 0.5 p) @?= 0.5
  
  , testCase "view at 0% is all empty" $
      let p = Progress.newProgress 10
          v = Progress.view p
      in assertBool "No filled chars" $ not (BS.elem (fromIntegral (fromEnum '\x2588')) v)
  
  , testCase "view at 100% is all filled" $
      let p = Progress.setPercent 1.0 (Progress.newProgress 10)
          v = Progress.view p
      in assertBool "No empty chars" $ not (BS.elem (fromIntegral (fromEnum '\x2591')) v)
  
  , testProperty "progress bar length is positive" $ property $ do
      w <- forAll $ Gen.int (Range.linear 5 100)
      pct <- forAll $ Gen.double (Range.linearFrac 0 1)
      let p = Progress.setPercent pct (Progress.newProgress w)
          v = Progress.view p
      Hedgehog.assert $ BS.length v > 0
  ]

-- Helpers

forM_ :: Monad m => [a] -> (a -> m ()) -> m ()
forM_ = flip mapM_

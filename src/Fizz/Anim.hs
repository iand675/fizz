{-# LANGUAGE StrictData #-}
{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Fizz.Anim
-- Description : Animation primitives
-- License     : BSD-3-Clause
--
-- Animation primitives including spring physics and easing functions.
-- This is a faithful port of harmonica.
--
-- = Usage
--
-- @
-- let spring = newSpring 1.0 0.5
-- let (value, spring') = step 0.016 spring  -- 16ms timestep
-- @

module Fizz.Anim
  ( -- * Spring Animation
    Spring
  , newSpring
  , springTarget
  , springValue
  , springVelocity
  , setTarget
  , step

    -- * Easing Functions
  , Easing
  , linear
  , easeInQuad
  , easeOutQuad
  , easeInOutQuad
  , easeInCubic
  , easeOutCubic
  , easeInOutCubic
  , easeInQuart
  , easeOutQuart
  , easeInOutQuart
  , easeInQuint
  , easeOutQuint
  , easeInOutQuint
  , easeInSine
  , easeOutSine
  , easeInOutSine
  , easeInExpo
  , easeOutExpo
  , easeInOutExpo
  , easeInCirc
  , easeOutCirc
  , easeInOutCirc
  , easeInBack
  , easeOutBack
  , easeInOutBack
  , easeInElastic
  , easeOutElastic
  , easeInOutElastic
  , easeInBounce
  , easeOutBounce
  , easeInOutBounce

    -- * Linear Interpolation
  , lerp
  , lerpColor
  ) where

import Control.DeepSeq (NFData)
import Data.Word (Word8)
import GHC.Generics (Generic)

-- | A spring for smooth animations
data Spring = Spring
  { springTarget_   :: !Double  -- ^ Target value
  , springValue_    :: !Double  -- ^ Current value
  , springVelocity_ :: !Double  -- ^ Current velocity
  , springStiffness :: !Double  -- ^ Spring stiffness (k)
  , springDamping   :: !Double  -- ^ Damping coefficient
  } deriving (Show, Eq, Generic)

instance NFData Spring

-- | Create a new spring with given stiffness and damping
newSpring :: Double -> Double -> Spring
newSpring stiffness damping = Spring
  { springTarget_   = 0
  , springValue_    = 0
  , springVelocity_ = 0
  , springStiffness = stiffness
  , springDamping   = damping
  }

-- | Get the spring's target value
springTarget :: Spring -> Double
springTarget = springTarget_

-- | Get the spring's current value
springValue :: Spring -> Double
springValue = springValue_

-- | Get the spring's current velocity
springVelocity :: Spring -> Double
springVelocity = springVelocity_

-- | Set a new target for the spring
setTarget :: Double -> Spring -> Spring
setTarget t s = s { springTarget_ = t }

-- | Step the spring simulation by dt seconds
-- Returns the new value and updated spring
step :: Double -> Spring -> (Double, Spring)
step dt s =
  let
    -- Spring force: F = -k * x
    -- Damping force: F = -c * v
    -- where x is displacement from target, v is velocity
    
    displacement = springValue_ s - springTarget_ s
    springForce = -springStiffness s * displacement
    dampingForce = -springDamping s * springVelocity_ s
    totalForce = springForce + dampingForce
    
    -- Euler integration (could use Verlet for better stability)
    newVelocity = springVelocity_ s + totalForce * dt
    newValue = springValue_ s + newVelocity * dt
    
    newSpring' = s
      { springValue_ = newValue
      , springVelocity_ = newVelocity
      }
  in
    (newValue, newSpring')

-- | An easing function takes a progress value [0, 1] and returns eased value [0, 1]
type Easing = Double -> Double

-- | Linear interpolation (no easing)
linear :: Easing
linear t = t

-- Quadratic easing

easeInQuad :: Easing
easeInQuad t = t * t

easeOutQuad :: Easing
easeOutQuad t = t * (2 - t)

easeInOutQuad :: Easing
easeInOutQuad t
  | t < 0.5   = 2 * t * t
  | otherwise = -1 + (4 - 2 * t) * t

-- Cubic easing

easeInCubic :: Easing
easeInCubic t = t * t * t

easeOutCubic :: Easing
easeOutCubic t = let t' = t - 1 in t' * t' * t' + 1

easeInOutCubic :: Easing
easeInOutCubic t
  | t < 0.5   = 4 * t * t * t
  | otherwise = (t - 1) * (2 * t - 2) * (2 * t - 2) + 1

-- Quartic easing

easeInQuart :: Easing
easeInQuart t = t * t * t * t

easeOutQuart :: Easing
easeOutQuart t = let t' = t - 1 in 1 - t' * t' * t' * t'

easeInOutQuart :: Easing
easeInOutQuart t
  | t < 0.5   = 8 * t * t * t * t
  | otherwise = let t' = t - 1 in 1 - 8 * t' * t' * t' * t'

-- Quintic easing

easeInQuint :: Easing
easeInQuint t = t * t * t * t * t

easeOutQuint :: Easing
easeOutQuint t = let t' = t - 1 in 1 + t' * t' * t' * t' * t'

easeInOutQuint :: Easing
easeInOutQuint t
  | t < 0.5   = 16 * t * t * t * t * t
  | otherwise = let t' = t - 1 in 1 + 16 * t' * t' * t' * t' * t'

-- Sinusoidal easing

easeInSine :: Easing
easeInSine t = 1 - cos (t * pi / 2)

easeOutSine :: Easing
easeOutSine t = sin (t * pi / 2)

easeInOutSine :: Easing
easeInOutSine t = -(cos (pi * t) - 1) / 2

-- Exponential easing

easeInExpo :: Easing
easeInExpo t
  | t == 0    = 0
  | otherwise = 2 ** (10 * (t - 1))

easeOutExpo :: Easing
easeOutExpo t
  | t == 1    = 1
  | otherwise = 1 - 2 ** (-10 * t)

easeInOutExpo :: Easing
easeInOutExpo t
  | t == 0    = 0
  | t == 1    = 1
  | t < 0.5   = 2 ** (20 * t - 10) / 2
  | otherwise = (2 - 2 ** (-20 * t + 10)) / 2

-- Circular easing

easeInCirc :: Easing
easeInCirc t = 1 - sqrt (1 - t * t)

easeOutCirc :: Easing
easeOutCirc t = let t' = t - 1 in sqrt (1 - t' * t')

easeInOutCirc :: Easing
easeInOutCirc t
  | t < 0.5   = (1 - sqrt (1 - 4 * t * t)) / 2
  | otherwise = (sqrt (1 - ((-2) * t + 2) ** 2) + 1) / 2

-- Back easing (overshoots)

easeInBack :: Easing
easeInBack t =
  let c1 = 1.70158
      c3 = c1 + 1
  in c3 * t * t * t - c1 * t * t

easeOutBack :: Easing
easeOutBack t =
  let c1 = 1.70158
      c3 = c1 + 1
      t' = t - 1
  in 1 + c3 * t' * t' * t' + c1 * t' * t'

easeInOutBack :: Easing
easeInOutBack t =
  let c1 = 1.70158
      c2 = c1 * 1.525
  in if t < 0.5
     then (2 * t) ** 2 * ((c2 + 1) * 2 * t - c2) / 2
     else ((2 * t - 2) ** 2 * ((c2 + 1) * (t * 2 - 2) + c2) + 2) / 2

-- Elastic easing

easeInElastic :: Easing
easeInElastic t
  | t == 0    = 0
  | t == 1    = 1
  | otherwise = -(2 ** (10 * t - 10)) * sin ((t * 10 - 10.75) * c4)
  where c4 = (2 * pi) / 3

easeOutElastic :: Easing
easeOutElastic t
  | t == 0    = 0
  | t == 1    = 1
  | otherwise = 2 ** (-10 * t) * sin ((t * 10 - 0.75) * c4) + 1
  where c4 = (2 * pi) / 3

easeInOutElastic :: Easing
easeInOutElastic t
  | t == 0    = 0
  | t == 1    = 1
  | t < 0.5   = -(2 ** (20 * t - 10) * sin ((20 * t - 11.125) * c5)) / 2
  | otherwise = (2 ** (-20 * t + 10) * sin ((20 * t - 11.125) * c5)) / 2 + 1
  where c5 = (2 * pi) / 4.5

-- Bounce easing

easeOutBounce :: Easing
easeOutBounce t
  | t < 1 / d1     = n1 * t * t
  | t < 2 / d1     = let t' = t - 1.5 / d1 in n1 * t' * t' + 0.75
  | t < 2.5 / d1   = let t' = t - 2.25 / d1 in n1 * t' * t' + 0.9375
  | otherwise      = let t' = t - 2.625 / d1 in n1 * t' * t' + 0.984375
  where
    n1 = 7.5625
    d1 = 2.75

easeInBounce :: Easing
easeInBounce t = 1 - easeOutBounce (1 - t)

easeInOutBounce :: Easing
easeInOutBounce t
  | t < 0.5   = (1 - easeOutBounce (1 - 2 * t)) / 2
  | otherwise = (1 + easeOutBounce (2 * t - 1)) / 2

-- | Linear interpolation between two values
lerp :: Double -> Double -> Double -> Double
lerp start end t = start + (end - start) * t

-- | Linear interpolation between two RGB colors
lerpColor :: (Word8, Word8, Word8) -> (Word8, Word8, Word8) -> Double -> (Word8, Word8, Word8)
lerpColor (r1, g1, b1) (r2, g2, b2) t =
  ( lerpWord8 r1 r2 t
  , lerpWord8 g1 g2 t
  , lerpWord8 b1 b2 t
  )
  where
    lerpWord8 :: Word8 -> Word8 -> Double -> Word8
    lerpWord8 a b t' = round (fromIntegral a + (fromIntegral b - fromIntegral a) * t')


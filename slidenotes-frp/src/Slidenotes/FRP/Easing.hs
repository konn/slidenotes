-- | Pure easing curves satisfying the boundary laws @f 0 == 0@ and @f 1 == 1@.
module Slidenotes.FRP.Easing
  ( Easing
  , clamp01
  , lerp
  , easeLinear
  , easeInQuad
  , easeOutQuad
  , easeInOutQuad
  , easeInCubic
  , easeOutCubic
  , easeInOutCubic
  , easeOutBack
  , easeOutExpo
  , easeSpring
  , parseEasing
  )
where

import Data.Text (Text)
import Data.Text qualified as T

-- | Normalized time curve mapping @[0, 1] -> Double@ with @f 0 == 0@ and @f 1 == 1@.
type Easing = Double -> Double

-- | Clamp a floating-point value to @[0, 1]@ (treating @NaN@ as @0@).
clamp01 :: Double -> Double
clamp01 t
  | isNaN t = 0
  | t <= 0 = 0
  | t >= 1 = 1
  | otherwise = t

-- | Linear interpolation between @a@ and @b@ at parameter @t@.
lerp :: Double -> Double -> Double -> Double
lerp a b t = a + (b - a) * t

-- | Identity easing: @t@.
easeLinear :: Easing
easeLinear = clamp01

-- | Quadratic ease-in: @t^2@.
easeInQuad :: Easing
easeInQuad t = let u = clamp01 t in u * u

-- | Quadratic ease-out: @1 - (1 - t)^2@.
easeOutQuad :: Easing
easeOutQuad t = let u = 1 - clamp01 t in 1 - u * u

-- | Symmetric quadratic ease-in-out.
easeInOutQuad :: Easing
easeInOutQuad t =
  let u = clamp01 t
   in if u < 0.5
        then 2 * u * u
        else 1 - ((-2 * u + 2) ** 2) / 2

-- | Cubic ease-in: @t^3@.
easeInCubic :: Easing
easeInCubic t = let u = clamp01 t in u * u * u

-- | Cubic ease-out: @1 - (1 - t)^3@.
easeOutCubic :: Easing
easeOutCubic t = let u = 1 - clamp01 t in 1 - u * u * u

-- | Symmetric cubic ease-in-out.
easeInOutCubic :: Easing
easeInOutCubic t =
  let u = clamp01 t
   in if u < 0.5
        then 4 * u * u * u
        else 1 - ((-2 * u + 2) ** 3) / 2

-- | Slight overshoot ease-out (Keynote @.pop@ feel).
easeOutBack :: Easing
easeOutBack t =
  let u = clamp01 t
      c1 = 1.70158
      c3 = c1 + 1
   in if u <= 0
        then 0
        else
          if u >= 1
            then 1
            else 1 + c3 * ((u - 1) ** 3) + c1 * ((u - 1) ** 2)

-- | Exponential ease-out.
easeOutExpo :: Easing
easeOutExpo t =
  let u = clamp01 t
   in if u <= 0
        then 0
        else
          if u >= 1
            then 1
            else 1 - (2 ** (-10 * u))

-- | Under-damped spring curve normalized to hit exact endpoints @0@ and @1@.
easeSpring :: Easing
easeSpring t =
  let u = clamp01 t
   in if u <= 0
        then 0
        else
          if u >= 1
            then 1
            else 1 - exp (-6 * u) * cos (2.5 * pi * u)

-- | Resolve a named easing curve (defaulting to 'easeOutCubic').
-- Accepts both kebab-case (@"out-cubic"@) and camelCase (@"easeOutCubic"@).
parseEasing :: Text -> Easing
parseEasing raw = case T.toLower (T.strip raw) of
  "linear" -> easeLinear
  "easelinear" -> easeLinear
  "in-quad" -> easeInQuad
  "easeinquad" -> easeInQuad
  "out-quad" -> easeOutQuad
  "easeoutquad" -> easeOutQuad
  "in-out-quad" -> easeInOutQuad
  "easeinoutquad" -> easeInOutQuad
  "in-cubic" -> easeInCubic
  "easeincubic" -> easeInCubic
  "out-cubic" -> easeOutCubic
  "easeoutcubic" -> easeOutCubic
  "in-out-cubic" -> easeInOutCubic
  "easeinoutcubic" -> easeInOutCubic
  "back" -> easeOutBack
  "out-back" -> easeOutBack
  "easeoutback" -> easeOutBack
  "expo" -> easeOutExpo
  "out-expo" -> easeOutExpo
  "easeoutexpo" -> easeOutExpo
  "spring" -> easeSpring
  "easespring" -> easeSpring
  _ -> easeOutCubic

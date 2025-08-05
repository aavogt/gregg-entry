module Rectangles (module Rectangles) where

import Control.Lens
import Data.Coerce
import Data.Foldable
import qualified Data.List.NonEmpty as NE
import Data.Semigroup
import Linear
import Raylib.Types
import Test.Hspec
import Test.QuickCheck

-- * Intervals

-- $intervals
-- V2 x x' is an interval from x to x'

-- | set/get the rectangle projection onto the vertical axis
vproj :: Lens' Rectangle (V2 Float)
vproj = lens get set
  where
    get (Rectangle _ y _ h) = V2 y (y + h)
    set (Rectangle x _ w _) (V2 y1 y2) = Rectangle x y1 w (y2 - y1)

-- | set/get the rectangle projection onto the horizontal axis
hproj :: Lens' Rectangle (V2 Float)
hproj = lens get set
  where
    get (Rectangle x _ w _) = V2 x (x + w)
    set (Rectangle _ y _ h) (V2 x1 x2) = Rectangle x1 y (x2 - x1) h

-- | split an interval into n adjacent intervals
-- which union to the original interval
isplit :: [Float] -> V2 Float -> [V2 Float]
isplit ws (V2 y1 y2) =
  let totalWeight = sum ws
      normalizedWeights = map (/ totalWeight) ws
      cumwt = scanl (+) 0 normalizedWeights
   in [ V2 (y1 + w * (y2 - y1)) (y1 + w' * (y2 - y1))
        | (w, w') <- zip cumwt (tail cumwt)
      ]

binterval :: [V2 Float] -> V2 Float
binterval [] = error "binterval: empty list"
binterval (x : xs) = foldl' join x xs
  where
    join (V2 a b) (V2 c d) = V2 (min a c) (max b d)

padInwards :: Float -> Rectangle -> Rectangle
padInwards n (Rectangle x y w h) = Rectangle (x + n) (y + n) (w - 2 * n) (h - 2 * n)

-- \ `hsplits n r` splits r horizontally into n equal rectangles
hsplits :: Int -> Rectangle -> [Rectangle]
hsplits n (Rectangle x y w h) =
  let subWidth = w / fromIntegral n
   in [Rectangle (x + fromIntegral i * subWidth) y subWidth h | i <- [0 .. n - 1]]

-- | `vsplits n r` splits r vertically into n equal rectangles
vsplits :: Int -> Rectangle -> [Rectangle]
vsplits n (Rectangle x y w h) =
  let subHeight = h / fromIntegral n
   in [Rectangle x (y + fromIntegral i * subHeight) w subHeight | i <- [0 .. n - 1]]

-- | `hwsplits ws r` splits r horizontally into rectangles, where
-- the widths are proportional to the elements of ws
hwsplits :: [Float] -> Rectangle -> [Rectangle]
hwsplits ws r = [r & hproj .~ i | i <- isplit ws (r ^. hproj)]

-- | `vwsplits ws r` splits r vertically into rectangles, where
-- the heights are proportional to the elements of ws
vwsplits :: [Float] -> Rectangle -> [Rectangle]
vwsplits ws r = [r & vproj .~ i | i <- isplit ws (r ^. vproj)]

transposed :: Rectangle -> Rectangle
transposed (Rectangle x y w h) = Rectangle y x h w

bbox :: [Rectangle] -> Rectangle
bbox rects = Rectangle minX minY (maxX - minX) (maxY - minY)
  where
    minX = minimum $ map (\(Rectangle x _ _ _) -> x) rects
    minY = minimum $ map (\(Rectangle _ y _ _) -> y) rects
    maxX = maximum $ map (\(Rectangle x _ w _) -> x + w) rects
    maxY = maximum $ map (\(Rectangle _ y _ h) -> y + h) rects

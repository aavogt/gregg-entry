-- reorder a list of colors such that adjacent colors are dissimilar

module PaletteSort (module PaletteSort) where

import Control.Lens
import Control.Monad
import Control.Monad.ST
import Data.Colour (Colour)
import Data.Colour.CIE
import Data.Colour.Palette.Types (Kolor)
import Data.Foldable
import Data.List
import Data.Maybe
import Data.Monoid
import Data.STRef
import qualified Data.Sequence as Seq
import Data.Traversable
import qualified Data.Vector.Unboxed as V
import qualified Data.Vector.Unboxed.Mutable as V
import Linear

subsequencesLen :: Int -> [a] -> [[a]]
subsequencesLen 0 _ = [[]]
subsequencesLen n xs = do
  x : xs <- [xs]
  map (x :) (subsequencesLen (n - 1) xs) ++ subsequencesLen n xs

-- | greedily maximize the CIE distance between vertically and
-- horizontally adjacent colors, when the colors are displayed in a grid of
-- width w.
-- It may also be desirable to consider a subset of colors,
-- such as with subsequencesLen
paletteSort :: [Kolor] -> [Int] -> [Kolor]
paletteSort colors widths = runST do
  let n = length colors
  v <- V.new n
  ifor_ colors \i c -> V.write v i (i, c ^. cieV3)

  let dist i j = do
        (i', c) <- V.read v i
        (j', d) <- V.read v j
        pure $ distance c d

  improved <- newSTRef False
  let go 0 = return ()
      go n = do
        writeSTRef improved False
        for_ [0 .. n - 2] \i -> do
          for_ [i + 1 .. n - 1] \j -> do
            (Sum dorig, Sum dswap) <- foldMap ?? widths $ \w -> do
              let nf k m = sum <$> mapM (dist m) (filter (< n) (neighbors w k))
              dorig <- (+) <$> nf i i <*> nf j j
              dswap <- (+) <$> nf i j <*> nf j i
              return (Sum dorig, Sum dswap)
            when (dswap < dorig) do
              V.swap v i j
              writeSTRef improved True
        readSTRef improved >>= \case
          True -> go (n - 1)
          False -> return ()

  go n -- n^3 at worst. Probably it only needs n^2
  let sc = Seq.fromList colors
  fromJust . mapM ((sc Seq.!?) . fst) . V.toList <$> V.freeze v

neighbors :: Int -> Int -> [Int]
neighbors w i = do
  let (q, r) = divMod i w
  [i - 1, i + 1, i - w, i + w] & filter \j -> 0 <= j && j < w * q

crossNeighbors :: Int -> Int -> [Int]
crossNeighbors w i = do
  let (q, r) = divMod i w
  [i - 1, i + 1, i - w, i + w] & filter \j -> 0 <= j && j < w * q

diagonalNeighbors :: Int -> Int -> [Int]
diagonalNeighbors w i = do
  let (q, r) = divMod i w
  [i - w - 1, i - w + 1, i + w - 1, i + w + 1] & filter \j -> 0 <= j && j < w * q

cieV3 :: (Fractional a) => Iso' (Colour a) (V3 a)
cieV3 = iso ((\(a, b, c) -> V3 a b c) . cieXYZView) (\(V3 x y z) -> cieXYZ x y z)

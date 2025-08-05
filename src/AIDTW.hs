{-# LANGUAGE OverloadedStrings #-}

{- ORMOLU_DISABLE -}
{- | Affine Invariant Discrete Time Warping (for k-nearest neighbors)

 Qiao 2006 doi: 10.1109/ICPR.2006.228
 expanded to be a single pass in ai-dtw.wxmx
 not clear if that's better numerically
 probably minpack etc. least squares is better, but
 I don't have the formulation for that

 TODO:

 3. interface like douglasPeucker? That is, aidtw should not be specialized
    on Pen but instead  (s -> V2 Double, f s)

 4. convergence criteria functions add axtol rxtol including
   matrix norms (Numeric.LinearAlgebra.norm_0 norm_1, norm_2 norm_Inf, norm_Frob ... )
   the angle r_th, norm of the translation (last column of M23)
   they are also combined in different ways (and/or)

 5. multicriteria: small rotations are much better, so it seems unfair to allow an
   arbitrary rotation here, and then penalize those solutions. They should have
   the chance to find the alignment with a constrained rotation.
   What does this mean in practice? Maybe the distance function has a penalty
   added proportional to the rotation, but the exact shape of that loss
   is unknown. Small rotations like <10 degrees should be free whereas 90° is
   stupid because it turns one symbol into another.

   similarly, the scale parameter `r` also needs to vary slowly,

  6. read ] L. Rabiner und B.H. Juang. "Fundamentals of Speech Recognition".
     Prentice Hall PTR. 1993 which covers the symmetrical dtw, it's probably
     the way I did it, ie. k index.

-}
{- ORMOLU_ENABLE -}
module AIDTW where

import Control.Lens
import Control.Monad
import Data.Coerce
import qualified Data.DTW as DTW
import Data.Function
import Data.List
import qualified Data.Map as M
import Data.Maybe
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VM
import Foreign
import Foreign.C
import Foreign.Storable.Generic
import GHC.Generics hiding (to)
import qualified Language.C.Inline as C
import Language.C.Inline.Context
import Language.C.Types
import Linear
import Pen

-- | AIDTW result struct in Haskell
data AIDTW = AIDTW
  { r_th, r_yrb, r_xrb, r_xtb, r_ytb, r_r :: !CFloat,
    r_n :: !CInt
  }
  deriving (Show, Generic)

instance GStorable AIDTW

C.context
  ( C.baseCtx
      <> C.vecCtx
      <> mempty
        { ctxTypesTable =
            M.fromList
              [ (Struct "result", [t|AIDTW|]),
                (Struct "point", [t|V2 CFloat|]),
                (Struct "ipoint", [t|V2 CInt|])
              ]
        }
  )
C.include "math.h"

-- * Time warping

knnUnwarped :: [(a, Seq Pen)] -> Seq Pen -> [(a, DTW.Result Float)]
knnUnwarped db q =
  db
    <&> _2
      %~ DTW.fastDtw (on distance (view penVec)) shrink 2 q -- TODO apply penVec before fastDtw...
    & sortOn (^. _2 . to DTW.cost)

shrink :: Seq a -> Seq a
shrink (a :< b :< cs) = b :< shrink cs
shrink x = x

-- * Time and Space warping

-- | state for each iteration of dtwTranslationSteps
type T = (Maybe (DTW.Result CFloat), Maybe AIDTW, M23 CFloat)

mktol f g (x, y) = fromMaybe False do
  x' <- g x
  y' <- g y
  Just (f x' y')

mkatol f t = mktol (\x y -> abs (x - y) < t) f

mkrtol f t = mktol (\x y -> abs (x - y) / max (abs x) (abs y) < t) f

aytol, rytol, athtol :: CFloat -> (T, T) -> Bool
aytol = mkatol (^? _1 . _Just . to DTW.cost)
rytol = mkrtol (^? _1 . _Just . to DTW.cost)
athtol = mkatol (^? _2 . _Just . to r_th)

-- | aidtw (Just 20) (aytol 1e-3 <||> rytol 1e-2)
--
-- computes a subset of the full M23 affine transformation,
-- translation/isotropic scale/rotation
aidtw ::
  -- | maximum iterations
  Maybe Int ->
  -- | convergence criterion
  ((T, T) -> Bool) ->
  Seq Pen ->
  Seq Pen ->
  -- | ((alignment, aidtw, m23), converged)
  IO (T, Bool)
aidtw maxit converged p q = iterateWhile2 maxit (curry converged) step t0
  where
    t0 = (Nothing,Nothing,) . asMatrix <$> warpingPath (makeijs withX) pv qv
    step (_, _, m) = do
      let r = withXM m
      aid <- warpingPath (makeijs r) pv qv
      return (Just r, Just aid, asMatrix aid)

    withXM m = DTW.fastDtw distance shrinkV 2 (mmuls pv) qv
      where
        mmuls = VS.map (\(V2 x y) -> m !* V3 x y 1)
    withX = DTW.fastDtw distance shrinkV 2 pv qv

    -- max or min will often be correct?
    makeijs = resultPathVS (VS.length pv + VS.length qv)
    pv, qv :: VS.Vector (V2 CFloat)
    pv = toVS p
    qv = toVS q

-- ** helpers for dtwTranslationStep

-- I could do solonarv's MVar mfix thunk together with the regular iterate might look better
-- which would generate [IO T] but allow reusing the previous evaluations
-- so I could evaluate the 1,2,3,4,5'th entry and only have 5 evaluations of the warpingPath
-- even though running the 5th by itself leads to 5 evaluations of the warpingPath
iterateWhile2 :: (Monad m) => Maybe Int -> (a -> a -> Bool) -> (a -> m a) -> m a -> m (a, Bool)
iterateWhile2 (Just 0) stop step mx0 = (,False) <$> mx0
iterateWhile2 maxit stop step mx0 = do
  x0 <- mx0
  x <- step x0
  if stop x x0 then return (x, True) else iterateWhile2 (fmap pred maxit) stop step (return x)

shrinkV :: (Storable a) => VS.Vector a -> VS.Vector a
shrinkV = VS.fromList . VS.ifoldr (\i x xs -> if odd i then x : xs else xs) []

toVS :: Seq Pen -> VS.Vector (V2 CFloat)
toVS p = VS.fromListN (Seq.length p) (p ^.. folded . penVec . _xy . coerced)

resultPathVS ::
  -- | output length
  Int ->
  DTW.Result a ->
  -- | padded at the end with -1,-1, if DTW.Result.path is too short
  VS.Vector (V2 CInt)
resultPathVS nmax result =
  VS.fromList $
    take nmax $
      map (\(x, y) -> fromIntegral <$> V2 x y) (DTW.path result ++ repeat (-1, -1))

-- *** Inline-c warpingPath

warpingPath ::
  -- | 'dtw' 'Result' 'path'
  VS.Vector (V2 CInt) ->
  VS.Vector (V2 CFloat) ->
  VS.Vector (V2 CFloat) ->
  IO AIDTW
warpingPath path r t =
  alloca \result -> do
    [C.exp|void { aidtw(
          $vec-ptr:(struct ipoint *path),
          $vec-len:path,
          $vec-ptr:(struct point *r),
          $vec-ptr:(struct point *t),
          $(struct result * result)) }
          |]
    peek result

-- | `xy' = asMatrix aidtw !*! V3 x y 1`
--
-- explicitly constructing a matrix is often slower?
asMatrix :: AIDTW -> M23 CFloat
asMatrix AIDTW {..} =
  V2
    (V3 ((-r_r) * cos r_th) (r_r * sin r_th) (r_xrb + r_r * cos r_th * r_xrb - r_r * sin r_th * r_yrb))
    (V3 ((-r_r) * sin r_th) ((-r_r) * cos r_th) (r_yrb + r_r * sin r_th * r_xrb - r_r * cos r_th * r_yrb))

[C.emitBlock|
typedef struct point { float x, y; } point;
typedef struct ipoint { int i, j; } ipoint;
typedef struct result {
  float th, yrb, xrb, xtb, ytb, r;
  int n;
} result;
void aidtw(ipoint *w, int n, point *t, point *r, result *res) {

  double sxt=0, syt=0, sxr=0, syr=0, syryt=0, sxrxt=0, sxryt=0, sxtyr=0, sytyt=0, sxtxt=0;
  int k = 0;
  for (; k < n; ++k) {
    if (w[k].i < 0 || w[k].j < 0) break;
    int i = w[k].i, j = w[k].j;
    sxt += t[i].x;
    syt += t[i].y;
    sxr += r[j].x;
    syr += r[j].y;
    syryt += r[j].y * t[i].y;
    sxrxt += r[j].x * t[i].x;
    sxryt += r[j].x * t[i].y;
    sxtyr += t[i].x * r[j].y;
    sytyt += t[i].y * t[i].y;
    sxtxt += t[i].x * t[i].x;
  }
  double xrb = sxr / n;
  double yrb = syr / n;
  double xtb = sxt / n;
  double ytb = syt / n;

  double c = syr * ytb + syt * yrb + sxr * xtb + sxt * xrb - syryt - sxrxt - syr * ytb - sxr * xtb;
  double d = sxr * ytb - sxt * yrb - syr * xtb + syt * xrb - sxryt + sxtyr - sxr * ytb + sxt * yrb;
  double e = (-2) * syt * ytb - 2 * sxt * xtb + sytyt + sxtxt - syt * ytb + sxt * xtb;

  double r_val = sqrt(c * c + d * d) / e;
  double th = atan2(c, d);

  /* or assign a compound literal? */
  res->n = k+1;
  res->xrb = xrb;
  res->yrb = yrb;
  res->xtb = xtb;
  res->ytb = ytb;
  res->th = th;
  res->r = r_val;
}; |]

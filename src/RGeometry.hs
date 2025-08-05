module RGeometry where

import Control.DeepSeq
import Control.Memory.Region (V)
import Control.Monad
import Control.Monad.IO.Class (MonadIO (..))
import Data.Coerce
import Data.Int
import qualified Data.Vector.SEXP
import qualified Data.Vector.SEXP as R
import qualified Data.Vector.SEXP.Mutable as MV
import Foreign hiding (void)
import qualified Foreign.R.Type as R
import H.Prelude as H
import Language.R.QQ
import Numeric.LinearAlgebra
import Numeric.LinearAlgebra.Devel (unsafeFromForeignPtr, unsafeToForeignPtr)
import qualified Unsafe.Coerce

{- but none of these are exported
class (Storable a) => Element a where
    constantD  :: a -> Int -> Vector a
    extractR :: MatrixOrder -> Matrix a -> CInt -> Vector CInt -> CInt -> Vector CInt -> IO (Matrix a)
    setRect  :: Int -> Int -> Matrix a -> Matrix a -> IO ()
    sortI    :: Ord a => Vector a -> Vector CInt
    sortV    :: Ord a => Vector a -> Vector a
    compareV :: Ord a => Vector a -> Vector a -> Vector CInt
    selectV  :: Vector CInt -> Vector a -> Vector a -> Vector a -> Vector a
    remapM   :: Matrix CInt -> Matrix CInt -> Matrix a -> Matrix a
    rowOp    :: Int -> a -> Int -> Int -> Int -> Int -> Matrix a -> IO ()
    gemm     :: Vector a -> Matrix a -> Matrix a -> Matrix a -> IO ()
    reorderV :: Vector CInt-> Vector CInt-> Vector a -> Vector a -- see reorderVector for documentation
    -}
instance Element Int32

testDelaunay :: IO ()
testDelaunay = runRegion do
  SomeSEXP (hexp -> H.Real v) <- [r| rnorm(20) |]
  let m = (10 >< 2) (R.toList v) :: Matrix Double
  r <- delaunayn m
  liftIO (print (fromRMatI 3 r))

-- call R delaunayn
-- delaynayn :: R.Vector s Double -> IO (R.Vector s Int)
delaunayn :: (MonadFail m, MonadR m) => Matrix Double -> m (R.Vector R.Int Int32)
delaunayn m = do
  m2 <- toRMat m
  SomeSEXP (hexp -> ~(H.Int r)) <-
    [r| geometry::delaunayn(m2_hs) |]
  return r

coloring m = do
  ij <- delaunayn m
  SomeSEXP (hexp -> ~(H.Int r)) <-
    [r| {
    ijs <- do.call(rbind, map(1:(ncol(ij_hs)-1), function(i) do.call(rbind, map(i : ncol(ij_hs), function(j) ij_hs[, c(i,j)]))))
    gr <- igraph::graph_from_edgelist(ijs)
    greedy_vertex_coloring(gr)
    }|]
  return r

toRMat :: (_) => Matrix Double -> m (SomeSEXP s)
toRMat mat = do
  let vs = toLists mat
      nr = fromIntegral (rows mat) :: Int32
      nc = fromIntegral (cols mat) :: Int32
      m :: R.Vector 'R.Real Double
      m = R.fromListN (fromIntegral nr * fromIntegral nc) (concat vs)
  [r| matrix(m_hs, nrow = nr_hs, ncol = nc_hs) |]

toRMat' :: (MonadFail m, MonadR m) => Matrix Double -> m (R.Vector R.Real Double)
toRMat' mat = do
  let (p, offset, len) = unsafeToForeignPtr (flatten mat)
      -- mat has a storable Vector
      nc = fromIntegral (cols mat) :: Int32
      nr = fromIntegral (rows mat) :: Int32
      m :: R.Vector 'R.Real Double
      m =
        Data.Vector.SEXP.Vector
          (Unsafe.Coerce.unsafeCoerce p)
          (fromIntegral offset - 6) -- it runs but this suggests there will be undefined memory access
          (fromIntegral len)
  SomeSEXP (hexp -> H.Real r) <- [r| matrix(m_hs, nrow = nr_hs, ncol = nc_hs) |]
  return r

fromRMat :: Int -> R.Vector R.Real Double -> Matrix Double
fromRMat n (Data.Vector.SEXP.Vector p o l) =
  reshape n $
    unsafeFromForeignPtr (Unsafe.Coerce.unsafeCoerce p) (fromIntegral o + 6) (fromIntegral l)

fromRMatI :: Int -> R.Vector R.Int Int32 -> Matrix Int32
fromRMatI n (Data.Vector.SEXP.Vector p o l) =
  reshape n $
    unsafeFromForeignPtr (Unsafe.Coerce.unsafeCoerce p) (fromIntegral o + 12) (fromIntegral l)

-- Only for n x 2 matrices
aidtw :: Matrix Double -> Matrix Double -> IO [Int32]
aidtw x y | all ((== 2) . cols) [x, y] = do
  H.runRegion do
    mx <- toRMat x
    my <- toRMat y
    m <-
      [r| {
      xw <- my_hs
      for (i in seq(5)) {
        m <- dtw::dtw(xw, my_hs)
        xjm <- function (j) mgcv::gam(my_hs[ m$index2, j ] ~ s(mx_hs[ m$index1, 1 ]) + s(mx_hs[ m$index1, 2 ]))
        xw <- sapply(1:ncol(mx_hs), function(j) predict(xjm(j)))
        # convergence? should s( ) be any different than inferring a rotation(index)?
        # somehow the character of the gam fit matters in addition to the fit.
      }
    } |]
    --
    return []
aidtw _ _ = error "aidtw: only for 2D matrices"

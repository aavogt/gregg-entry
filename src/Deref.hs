{-# LANGUAGE TypeFamilies #-}

module Deref (deref, underef, derefed_, DerefedConst) where

import Control.Lens hiding (Const)
import Control.Monad
import Data.Data
import Data.Generics
import Data.IORef
import Unsafe.Coerce

type family Const a b where
  Const a b = a

type family DerefedConst a where
  DerefedConst (z a b c d e f g h) = z (DerefedConst a) (DerefedConst b) (DerefedConst c) (DerefedConst d) (DerefedConst e) (DerefedConst f) (DerefedConst g) (DerefedConst h)
  DerefedConst (z a b c d e f g) = z (DerefedConst a) (DerefedConst b) (DerefedConst c) (DerefedConst d) (DerefedConst e) (DerefedConst f) (DerefedConst g)
  DerefedConst (z a b c d e f) = z (DerefedConst a) (DerefedConst b) (DerefedConst c) (DerefedConst d) (DerefedConst e) (DerefedConst f)
  DerefedConst (f a b c d e) = f (DerefedConst a) (DerefedConst b) (DerefedConst c) (DerefedConst d) (DerefedConst e)
  DerefedConst (f x y z w) = f (DerefedConst x) (DerefedConst y) (DerefedConst z) (DerefedConst w)
  DerefedConst (f x y z) = f (DerefedConst x) (DerefedConst y) (DerefedConst z)
  DerefedConst (f x y) = f (DerefedConst x) (DerefedConst y)
  DerefedConst (IORef a) = a
  DerefedConst (f x) = f (DerefedConst x)
  DerefedConst a = a

type family DerefedCU a where
  DerefedCU (z a b c d e f g h) = z (DerefedCU a) (DerefedCU b) (DerefedCU c) (DerefedCU d) (DerefedCU e) (DerefedCU f) (DerefedCU g) (DerefedCU h)
  DerefedCU (z a b c d e f g) = z (DerefedCU a) (DerefedCU b) (DerefedCU c) (DerefedCU d) (DerefedCU e) (DerefedCU f) (DerefedCU g)
  DerefedCU (z a b c d e f) = z (DerefedCU a) (DerefedCU b) (DerefedCU c) (DerefedCU d) (DerefedCU e) (DerefedCU f)
  DerefedCU (f a b c d e) = f (DerefedCU a) (DerefedCU b) (DerefedCU c) (DerefedCU d) (DerefedCU e)
  DerefedCU (f x y z w) = f (DerefedCU x) (DerefedCU y) (DerefedCU z) (DerefedCU w)
  DerefedCU (f x y z) = f (DerefedCU x) (DerefedCU y) (DerefedCU z)
  DerefedCU (f x y) = f (DerefedCU x) (DerefedCU y)
  DerefedCU (IORef a) = C ()
  DerefedCU (f x) = f (DerefedCU x)
  DerefedCU a = a

deref :: forall a. (Typeable a, Data (DerefedCU a)) => a -> IO (DerefedConst a)
deref = fmap (unsafeCoerce :: DerefedCU a -> DerefedConst a) . everywhereM tr . (unsafeCoerce :: a -> DerefedCU a)
  where
    tr :: GenericM IO
    tr = mkM $ \(C (x :: ())) -> do
      x <- readIORef (unsafeCoerce x)
      return (C x)

underef :: forall a. (Typeable a, Data (DerefedCU a)) => a -> DerefedConst a -> IO ()
underef a b = void $ go (unsafeCoerce a :: DerefedCU a) (unsafeCoerce b :: DerefedCU a)
  where
    f :: GenericQ (GenericQ (IO ()))
    f = mkQ (const (return ())) $ \(CU x) -> mkQ (return ()) $ \(CU y) -> do
      writeIORef (unsafeCoerce x) y

    go :: GenericQ (GenericQ (IO ()))
    go x y = do
      f x y
      when (toConstr x == toConstr y) $ sequence_ $ gzipWithQ go x y

derefed :: (Typeable a, Data (DerefedCU a)) => Setter' (IO a) (DerefedConst a)
derefed = derefed_ . mapped . _2 -- the types match up but I don't think this one can still be a getter because that implies unsafePerformIO

derefed_ :: (Typeable a, Data (DerefedCU a)) => Lens' (IO a) (IO (a, DerefedConst a))
derefed_ f x =
  f (do x <- x; d <- deref x; return (x, d)) <&> \xd -> do
    (x, d) <- xd
    underef x d
    return x

-- the types match up but (const x)
-- is worse than sharing the original

-- | this old trick I added to https://wiki.haskell.org/index.php?title=Scrap_your_boilerplate#fmap
newtype C a = C a deriving (Data)

pattern CU :: () -> C ()
pattern CU a = C a

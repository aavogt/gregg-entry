-- WIP
module LensIO where

import Control.Lens
import Control.Lens.Action
import Control.Lens.Action.Internal
import Control.Monad
import Control.Monad.IO.Class
import Data.IORef

type LensIO' s a = forall m. (MonadIO m) => LensLike' m (m s) (m a)

ioref :: (MonadIO m) => LensLike' m (m (IORef a)) (m a)
ioref f r = do
  x <- r
  b' <- join (f (liftIO (readIORef x)))
  return $ do
    liftIO $ writeIORef x b'
    return x

viewIO :: (MonadIO m) => LensIO' s a -> s -> m a
viewIO l s = do
  r <- liftIO $ newIORef (error "viewIO empty traversal")
  _ <-
    l
      ( \mx -> do
          x <- mx
          liftIO $ writeIORef r x
          return mx
      )
      (return s)
  liftIO $ readIORef r

toListOfIO :: (MonadIO m) => LensIO' s a -> s -> m [a]
toListOfIO l s = do
  r <- liftIO $ newIORef []
  _ <-
    l
      ( \mx -> do
          x <- mx
          liftIO $ modifyIORef r (x :)
          return mx
      )
      (return s)
  liftIO $ readIORef r

overIO :: (MonadIO m) => LensIO' s a -> (a -> m a) -> s -> m s
overIO l f s = join $ l (\x -> return $ f =<< x) (return s)

-- or the two *->* types are to be related as:
-- Effective m r f =>
-- effective :: m r -> f a
-- ineffective :: f a -> m r
-- or try to make a setter over
-- type Action m s a = forall f r. Effective m r f => (a -> f a) -> s -> f s
-- Action m (m s)
-- the problem is that the writeIORef isn't happening
ioref_ :: Action IO (MV a) a
ioref_ f (MV r) = fmap (MV r <>) $ effective $ do
  a <- either readIORef return =<< r
  ineffective (f a)

-- ioref = acts readIORef
-- the Functor f, Contravariant f prevent access to the result of the action
-- the Applicative f instance will mappend the values
-- so it might be possible with a Monoid?

newtype MV a = MV (IO (Either (IORef a) a))

instance Semigroup (MV a) where
  MV a <> MV b = MV $ do
    a' <- a
    b' <- b
    case (a', b') of
      (Left r, Right v) -> writeIORef r v >> return (Left r)
      (Left r, Left r') -> return (Left r)
      (Right v, Left r) -> writeIORef r v >> return (Left r)
      (Right v, Right v') -> return (Right v)

module Args
  ( GreggEntry2 (..),
    getArgs,
    currentSize,
  )
where

import Control.Lens
import Control.Monad
import Data.Char
import Data.Data
import Data.List
import Data.Maybe
import Data.Ord (clamp)
import Debug.Trace
import Raylib.Types (TraceLogLevel (..))
import System.Console.CmdArgs
import System.Process
import Text.Printf (printf)
import Text.Read
import Text.Regex.Applicative
import Text.Regex.Applicative.Common

-- what am I supposed to configure here?
-- whether settings is popped out,
-- text for flite/speak
-- I'm using cmdargs for whenLoud, whenNormal
-- this should affect raylib's logging too.
-- there are several possible ways this program will run,
--
-- toGreggEntry2 would be nicer if it was a HList?
data GreggEntry = GreggEntry
  { db :: FilePath,
    raylibVerbosity :: Maybe Int,
    window :: String
  }
  deriving (Show, Data)

data GreggEntry2 = GreggEntry2
  { db :: FilePath,
    raylibVerbosity :: Maybe TraceLogLevel,
    windowX, windowY :: Int
  }
  deriving (Show)

getArgs :: IO GreggEntry2
getArgs = do
  args <- cmdArgs greggEntry
  mxy <- currentSize
  let (warnings, args2) = toGreggEntry2 args mxy
  mapM_ putStrLn warnings
  return args2

toGreggEntry2 :: GreggEntry -> Maybe (Int, Int) -> ([String], GreggEntry2) -- warnings, new value
toGreggEntry2 GreggEntry {..} mxy = traceShow window $ GreggEntry2 db <$> verb <*> windowX <*> windowY
  where
    (windowX, windowY) = case (readMaybe (takeWhile (/= 'x') window), readMaybe (drop 1 (dropWhile (/= 'x') window)), mxy) of
      (Just x, Just y, _) -> (pure x, pure y)
      (Just x, Nothing, _) -> (pure x, pure $ x * 9 `div` 16)
      (_, _, Just (x, y)) -> (pure x, pure y)
      _ -> (([printf "can't parse %s; default window dimensions 1920x1080 used" window], 1920), pure 1080)
    -- but it should just get the screen size from xandr?
    verb = case raylibVerbosity of
      Nothing -> ([], Nothing)
      Just x ->
        let y = clampedToEnum x
         in ( do
                guard $ fromEnum y /= x
                [printf "requested raylib verbosity %d clamped to %d (%s)" x (fromEnum y) (show y)],
              Just y
            )

currentSize :: IO (Maybe (Int, Int))
currentSize = do
  output <- readCreateProcess (shell "xrandr | head -n1") ""
  print output
  return $ findFirstInfix re output <&> view _2
  where
    re = (,) <$> (string "current " *> decimal) <*> (string " x " *> decimal)

--  case stripPrefix "current " output of
--    Just rest -> do
--      (x, 'x' : y) <- Just $ span (/= 'x') rest
--      liftM2 (,) (readMaybe x) (readMaybe (takeWhile isDigit y))
--    Nothing -> Nothing

-- | clampedToEnum is toEnum, except it returns the nearest value instead of an error
clampedToEnum :: (Enum a, Bounded a) => Int -> a
clampedToEnum x = y
  where
    lower = fromEnum $ minBound `asTypeOf` y
    upper = fromEnum $ maxBound `asTypeOf` y
    y = toEnum $ clamp (lower, upper) x

greggEntry =
  GreggEntry
    { db = "gregg.db" &= typ "DB" &= help "sqlite3 database",
      raylibVerbosity = Nothing &= help ("raylib verbosity level\n" ++ raylibTrace),
      window = "1920x1080" &= help "window size" &= opt ""
    }
    &= verbosity

raylibTrace = unlines [printf "%d for %s" (fromEnum x) (show (x :: TraceLogLevel)) | x <- guniverse]

-- | emulate a Bounded instance with Data,
gminBound :: (Data a) => a
gminBound =
  let r = fromJust $ constr0 $ head $ dataTypeConstrs (dataTypeOf r)
   in r

gmaxBound :: (Data a) => a
gmaxBound =
  let r = fromJust $ constr0 $ last $ dataTypeConstrs (dataTypeOf r)
   in r

guniverse :: forall a. (Data a) => [a]
guniverse = mapMaybe constr0 $ dataTypeConstrs $ dataTypeOf (undefined :: a)

constr0 :: (Data a) => Constr -> Maybe a
constr0 = gunfold (<*> gminBound) Just

deriving instance Bounded TraceLogLevel

deriving instance Data TraceLogLevel

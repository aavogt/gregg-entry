{-# LANGUAGE OverloadedStrings #-}

module DB where

import qualified Control.Foldl as F
import Control.Lens
import Data.Either
import Data.Foldable
import Data.IORef
import Data.Maybe
import Data.Monoid (Sum (Sum))
import Data.Sequence (Seq)
import qualified Data.Sequence as S
import Database.SQLite.Simple
import Linear
import Pen (dpVec)
import System.Console.CmdArgs.Verbosity
import Text.Printf
import Text.Show.Pretty (pPrint)

-- | Initialize the database
--
-- one track
--
-- https://logica.dev/
initGreggDb :: FilePath -> IO Connection
initGreggDb db = do
  con <- open db
  execute_ con "CREATE TABLE IF NOT EXISTS words (word TEXT NOT NULL)"
  execute_ con "CREATE TABLE IF NOT EXISTS tags (word INT NOT NULL, FOREIGN KEY (word) REFERENCES words(rowid))"
  execute_ con "CREATE TABLE IF NOT EXISTS signs (tag INT, FOREIGN KEY (tag) REFERENCES tags(rowid))"
  execute_
    con
    "CREATE TABLE IF NOT EXISTS strokes (sign INT NOT NULL, xmin REAL NOT NULL, xbar REAL NOT NULL, \
    \ xmax REAL NOT NULL, ymin REAL NOT NULL, ybar REAL NOT NULL, ymax REAL NOT NULL, FOREIGN KEY (sign) REFERENCES signs(rowid))"
  execute_
    con
    "CREATE TABLE IF NOT EXISTS tracks (stroke INT NOT NULL, x REAL NOT NULL, y REAL NOT NULL, p REAL NOT NULL, \
    \ t REAL NOT NULL, FOREIGN KEY (stroke) REFERENCES strokes(rowid))"
  return con

highestKey :: Connection -> Query -> IO (Maybe Int)
highestKey con tableName = fmap fromOnly . listToMaybe <$> query_ con ("SELECT max(rowid) FROM " <> tableName)

insertTrack :: Connection -> Seq (Either (IORef Bool) (V4 Float)) -> IO ()
insertTrack con track = withTransaction con do
  track <- track & traversed . _Left %%~ readIORef
  let tss = split2 $ S.dropWhileL isLeft track

  whenLoud do
    putStrLn "insertTrack begin\n"
    pPrint $ track <&> _Right %~ const (Sum 1) & collapseRights
    pPrint $ tss <&> mapped %~ length
  -- the very first element of tss is empty
  -- `tss <&> mapped %~ length` = [0]

  for_ tss \ts -> do
    execute_ con "INSERT INTO signs DEFAULT VALUES"
    sign <- lastInsertRowId con
    whenLoud $ print sign
    whenLoud $ printf "sign = %d, length(ts) = %d, map length ts = %s\n" sign (length ts) (show (map length ts))
    for_ ts \t -> do
      let mmm1 = V3 <$> F.minimum <*> F.maximum <*> (Just <$> F.mean)
          mmm = V2 <$> lmap (view _x) mmm1 <*> lmap (view _y) mmm1
      let V2 (V3 xmin xmax xbar) (V3 ymin ymax ybar) = F.fold mmm t
      execute
        con
        "INSERT INTO strokes (sign, xmin, xbar, xmax, ymin, ybar, ymax) VALUES (?, ?,?,?, ?,?,?)"
        (sign, xmin, xbar, xmax, ymin, ybar, ymax)
      stroke <- lastInsertRowId con
      whenLoud $ printf "stroke = %d\nlength(t) = %d\n" stroke (length t)
      -- t' <- dpVec (^. _xy) 0.1 t -- within 2 pixels
      for_ t \(V4 x y p t) -> do
        execute con "INSERT INTO tracks (stroke, x, y, p, t) VALUES (?, ?,?,?,?)" (stroke, x, y, p, t)
        whenLoud $ print (stroke, x, y, p, t)
  whenLoud $ putStrLn "insertTrack end\n"

collapseRights :: (Monoid b) => Seq (Either a b) -> Seq (Either a b)
collapseRights (Right x :< Right y :< xs) = collapseRights (Right (x <> y) :< xs)
collapseRights (x :< xs) = x :< collapseRights xs
collapseRights Empty = Empty

split2 :: Seq (Either Bool a) -> [[[a]]] -- lastPoint = head (xs !! sign !! stroke)
split2 (Left True :< xs) = (Empty :< Empty) :< split2 xs -- new sign
split2 (Left False :< xs) = split2 xs & _head %~ (Empty :<) -- new stroke in the same sign
split2 (Right x :< xs) = split2 xs & _head . _head %~ (x :<)
split2 Empty = Empty :< Empty

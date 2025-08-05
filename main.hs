{-# LANGUAGE OverloadedRecordDot #-}
{-# HLINT ignore "Using <&> on tuple" #-}
-- v_x is !(readIORef v)
{-# OPTIONS_GHC -F -pgmF arrowoppp -optF v_ -fplugin=MonadicBang #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Main (module Main) where

import AIDTW
import Args
import Control.Applicative
import Control.Lens
import Control.Lens.Unsound
import Control.Monad
import DB
import Data.Colour.CIE (cieXYZ, cieXYZView)
import Data.Colour.Palette.BrewerSet
import Data.Colour.Palette.RandomColor (randomCIELab)
import Data.Colour.SRGB
import Data.Foldable
import Data.Function (on)
import Data.IORef
import Data.List
import Data.List.Split (chunksOf)
import qualified Data.Map as M
import Data.Maybe
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Foreign.C
import Linear
import PaletteSort
import Pen
import Raylib.Core
import Raylib.Core.Shapes
import Raylib.Types
import qualified Raylib.Types as Color
import Raylib.Util
import qualified Raylib.Util.Colors as Color
import Raylib.Util.GUI hiding (guiSpinner)
import qualified Raylib.Util.GUI as Raylib
import Rectangles
import StaticVars
import System.Cmd
import System.Console.CmdArgs.Verbosity
import System.Directory
import System.Exit
import System.Process
import Text.Printf
import Text.Show.Pretty
import Zenity

-- * color assignment

-- $assignment
--
-- the pen coordinates are stored as
-- tracks :: IORef [Either (IORef Bool) Vector2]
-- penTracks :: IORef [Either (IORef Bool) Pen]
--
-- the Left IORef separates pen strokes, and the value in the IORef
-- is True when the two sequences belong to the same wordsign.
--
-- For now I just assign colors in time-order. In RGeometry.hs
-- there is a coloring :: Matrix Double -> IO (Vector Int32)
-- which calls igraph's heuristic graph coloring on the delaunay triangulation.
-- But this is not incremental.

-- ** color picker

deriving instance Enum ColorCat

deriving instance Bounded ColorCat

deriving instance Show ColorCat

kcolor :: Iso' Kolor Color
kcolor = iso (\k -> let RGB r g b = toSRGB24 k in Color.Color r g b 255) (\(Color.Color r g b _) -> sRGB24 r g b)

guiSpinner :: (_) => Rectangle -> Maybe String -> IORef Int -> Int -> Int -> IO Bool
guiSpinner r n val lower upper = do
  let editable :: IORef Bool = $(static [|True|])
  -- currently this is one variable for every use of guiSpinner. One way to fix
  -- that is to turn guiSpinner into TH, which can't be typed TH because the
  -- implicit parameter has to be chosen?
  --
  -- Another option is to have an extra argument to static?
  -- \$(static [|True|]) :: Proxy n -> Bool
  -- or -XRequiredTypeArguments?
  -- also this ugliness with val' would be fixed by either arrowoppp or VVariable
  (r, val') <- Raylib.guiSpinner r n v_val lower upper v_editable
  writeIORef editable r
  let b = v_val /= val'
  writeIORef val val'
  return b

-- | raylib palette picker widget
-- what if I want random palettes?
-- I want pseudorandom colors
colorSchemes ::
  (_) =>
  Rectangle ->
  -- | changed
  IO (Maybe (Int, [Kolor]))
colorSchemes r = do
  let selColor = $(static [|minBound|])
  let colors = $(staticIO [|replicateM 64 randomCIELab|])
  let nColors = $(static [|5|])
  let w0 = $(static [|7|])
  let w1 = $(static [|10|])
  let ew0 = $(static [|True|])
  let ew1 = $(static [|True|])

  let (r1 : r2 : rs) = vsplits 10 r
  let [r11, r12, r13] = hsplits 3 r2
  nch <- guiSpinner r11 (Just "nColors") nColors 1 8

  (ew0', w0') <- guiValueBox r12 (Just "w0") v_w0 2 (v_w1 - 1) v_ew0
  (ew1', w1') <- guiValueBox r12 (Just "w1") v_w0 (v_w0 + 1) 20 v_ew1
  -- soon arrowoppp will support (v_ew0, v_w0) <- ...
  -- and then the following will be unnecessary
  -- and/or guiValueBox can be wrapped in a version that takes the IORefs and sets them
  writeIORef ew0 ew0'
  writeIORef ew1 ew1'
  writeIORef w0 w0'
  writeIORef w1 w1'

  let [r21, r22, r23] = hsplits 3 r2

  bval <- guiButton r21 (Just "new")
  bord <- guiButton r22 (Just "shuffle")

  -- paletteSort :: [Kolor] -> [Int] -> [Kolor]
  -- swathGrid w h :: [Color] -> Rectangle -> IO ()
  -- replicateM n randomCIELab :: IO [Kolor]
  -- map (^. kcolor) :: [Kolor] -> [Color]
  let c = map (\n -> (n, brewerSet n v_nColors <&> view kcolor)) [minBound .. maxBound]

  swathResult <-
    zipWithM
      ( \(n, c) r ->
          let r' = padInwards (if n == v_selColor then 2 else 0) r
           in (n,c,) <$> guiButton r' Nothing <* swaths (map (view kcolor) c) (padInwards 2 r)
      )
      (zip [0 ..] $ chunksOf 8 v_colors)
      rs

  for_ swathResult \(n, _, b) -> do
    when b (writeIORef selColor n)

  return $ listToMaybe [(n, c) | (n, c, True) <- swathResult]

-- * layout

-- $layout compare with `hgcode/src/Layout.hs` which has the number of splits
-- inferred from the result type (tuple size).

-- | draw the colors as vertical sub-rectangles
-- https://hackage.haskell.org/package/palette-0.3.0.3/docs/Data-Colour-Palette-BrewerSet.html#t:ColorCat
swaths :: [Color] -> Rectangle -> IO ()
swaths cs r = for_ (hsplits (length cs) r `zip` cs) (uncurry drawRectangleRec)

swathGrid :: Int -> Int -> [Color] -> Rectangle -> IO ()
swathGrid h w cs r = for_ (chunksOf w cs `zip` vsplits h r) (uncurry swaths)

-- ./fish.py ws
-- needs ~/Downloads/fish/entrypoint.sh to be running
speak ws = rawSystem "flite" ["-t", ws]

-- | rotate the sequence to the left until the predicate is true
-- for the first element
rotateUntil :: (a -> Bool) -> Seq a -> Seq a
rotateUntil p (Seq.breakl p -> (xs, ys)) = ys <> xs

-- | call xinput to disable the pen as a mouse
disablePenMouse :: IO ()
disablePenMouse = do
  ns <-
    fromMaybe []
      . mapM (stripPrefix "id=")
      . concatMap words
      . lines
      <$> readCreateProcess (shell "xinput list | grep G430S") ""
  mapM_ (callCommand . ("xinput disable " ++)) ns
  whenLoud $ putStrLn $ "xinput disabled " ++ show ns

popQueueUntil :: IORef (Seq p) -> (p -> Bool) -> IO (Seq p)
popQueueUntil r k = atomicModifyIORef' r (Seq.spanr k)

mainLoop :: (_) => IO ()
mainLoop = do
  Just rg <- let ?dev = "" in evtestRange (Just 100000)
  (penEv, _) <- let ?dev = "" in xpPenThread

  let windowSize = V2 ?args.windowX ?args.windowY <&> fromIntegral

  let -- scale the [0,1] range up to the window size
      windowSized :: Iso' (V4 Float) (V4 Float)
      windowSized = iso (_xy *~ windowSize) (_xy *~ recip windowSize)

  let popPenQueue = atomicModifyIORef' penEv \v ->
        ( Seq.empty,
          groupBy (on (==) allButtons) (toList v)
        )
          <&> map \xs ->
            (head xs, xs <&> view (scalePen rg . windowSized))

  let pushLPenQueue :: (Pen, [V4 Float]) -> IO ()
      pushLPenQueue (x, ps) = modifyIORef' penEv (<> sq)
        where
          sq = Seq.fromList $ ps <&> \p -> x & scalePen rg . windowSized .~ p

  track <- newIORef Seq.empty
  penTrack <- newIORef Seq.empty

  lastTime <- newIORef (0, 0)

  draw <- newIORef (return () :: IO ())

  outfile <- newIORef "tracks.zstd"
  lastGap <- newIORef =<< newIORef False
  llastGap <- newIORef =<< readIORef lastGap

  palette <- newIORef . Seq.fromList . flip zip [0 ..] . map (^. kcolor) =<< replicateM 5 randomCIELab
  -- brewerSet minBound 5 <&> view kcolor & (`zip` [0 ..]) & Seq.fromList
  let col = (^?! _head . _1) <$> readIORef palette
  let colPop = atomicModifyIORef' palette (\(c :< cs) -> (cs :> c, fst c))
  let resetPalette = modifyIORef' palette (rotateUntil ((== 0) . snd))

  withWindow (windowSize ^. _1 & round) (windowSize ^. _2 & round) "gregg" 60 \wr -> do
    do
      v <- -- convert the cmdargs verbosity as raylib verbosity
        getVerbosity <&> \case
          Quiet -> LogError
          Normal -> LogWarning
          Loud -> LogDebug
      setTraceLogLevel $ fromMaybe v $ raylibVerbosity ?args

    drawing $ clearBackground Color.white
    forever do
      let nframe = $(static [|0|])
      modifyIORef' nframe (\n -> (n + 1) `mod` 30)
      c <- windowShouldClose
      when c exitSuccess

      drawing $ do
        mode2D (Camera2D 0 0 0 1) $ do
          do
            -- when (all null v_track) $ clearBackground Color.white
            when (0 == v_nframe) do
              clearBackground Color.white
              join (readIORef draw)
              resetPalette

          let settingsBox = Rectangle 0 0 500 500
          let settingsButtonBox = Rectangle 0 0 40 40
          let settingsOpen = $(static [|False|])
          let clearButton = $(static [|False|])
          do
            b1 <- guiButton settingsButtonBox (Just "|||")
            when b1 $ modifyIORef' settingsOpen not
            when v_settingsOpen do
              bclose <- guiWindowBox settingsBox (Just "settings")
              when bclose do
                modifyIORef' settingsOpen (const False)
                writeIORef nframe (-1) -- forces redraw of everything
                -- checkbox for save?
              writeIORef clearButton =<< guiButton (Rectangle 0 80 200 40) (Just "clear & save")

              selOutfile <- guiButton (Rectangle 0 120 200 40) (Just v_outfile)
              when selOutfile do
                mr <- zenity def $ FileSelection $ FileSelectionFlags (Just v_outfile) False True False
                for_ mr \r -> do
                  pwd <- getCurrentDirectory
                  writeIORef outfile (fromMaybe r (stripPrefix (pwd ++ "/") r))

              mnewScheme <- colorSchemes (Rectangle 0 160 200 200)
              for_ mnewScheme (writeIORef palette . Seq.fromList . flip zip [0 :: Int ..] . map (view kcolor) . snd)

          do
            spacebar <- isKeyReleased KeySpace
            when (v_clearButton || spacebar) do
              writeIORef track mempty
              pt <- atomicModifyIORef' penTrack (mempty,)
              insertTrack ?con pt
              writeIORef penEv mempty
              writeIORef draw resetPalette

          noPen <- do
            p <- getMousePosition
            let inOpenSettings = v_settingsOpen && inRectangle settingsBox p
            return $ inOpenSettings || inRectangle settingsButtonBox p

          -- mouse wheel to change more iorefs beyond the llastGap?
          -- it sort of needs a cursor, which means the mouse position will have an influence.

          -- if the pen draws a line that crosses a previous one,
          -- what about deletions? There is no undo button, but a certain kind of crossing out could work.
          -- Bently Ottmann would give the intersection
          -- and then I check that the combination is not like quantity or quantitative, where the second stroke
          -- crosses the first going upwards? But the question mark is also different? It usually has the downwards
          -- stroke first. So "crossing out" can now mean that the downwards stroke is drawn second.

          --- pen events
          strokes <- popPenQueue
          -- mq is the Pen before the current queue
          mq :: Maybe (Pen, V4 Float) <- atomicModifyIORef' $(static [|Nothing|]) \p ->
            let q = strokes ^? _head <&> _2 %~ head in (q <|> p, p)

          for_ (strokes `zip` (map (\(a, b) -> Just (a, head b)) (drop 1 strokes) ++ [mq])) \((b, ps), md) -> do
            let pressed f = changed f (b, fmap fst md)
                released f = pressed (not . f)
                down f = f b
                up f = not (down f)

            -- dpVec
            ps_ <- dpVec (view _xy) 10 (uniqOn (view _xy) ps) <&> Seq.fromList

            trv <- readIORef track
            let dr = do
                  case trv of
                    Left v :< _ -> do
                      b <- readIORef v
                      when b $ void colPop
                    _ -> return ()
                  case (ps_, Seq.singleton . snd <$> md) of
                    (a :< Empty, Nothing) -> drawCircleV (a ^. _xy) (8 * a ^. _z) =<< col
                    (_, mq0) -> for_ (zipTail (ps_ <> fromMaybe mempty mq0)) \(p, q) ->
                      drawLineEx (p ^. _xy) (q ^. _xy) (max 1 (4 * (p ^. _z + q ^. _z))) =<< col
                  where
                    zipTail xs = Seq.zip xs (Seq.drop 1 xs)

            when (down _penTouch) do
              modifyIORef' penTrack (Seq.fromList (map Right ps) <>)
              modifyIORef' track (fmap Right ps_ <>)
              modifyIORef draw (>> dr)
              writeIORef nframe (-1)

            when (released _penTouch) do
              putStrLn "touch released"
              r <- newIORef True
              writeIORef llastGap =<< atomicModifyIORef' lastGap (r,)
              modifyIORef' track (\xs -> Left r :< fmap Right ps_ <> xs)
              modifyIORef' penTrack (\xs -> Left r :< Seq.fromList (map Right ps) <> xs)
              modifyIORef draw (>> dr)

            when (pressed _penStylus2) do
              putStrLn "pressed"
              r <- readIORef lastGap
              modifyIORef' r not
              writeIORef nframe (-1)

            when (pressed _penStylus) do
              putStrLn "pressed"
              r <- readIORef llastGap
              modifyIORef' r not
              writeIORef nframe (-1)

-- pressed _penTool
-- depending on (b,md)

-- I am still not back at the old functionality
-- I still need to identify the pen-up events.
-- I can draw the yellow lines. Most of the points are singular?

-- * falling and rising edges

changed :: (Pen -> Bool) -> (Pen, Maybe Pen) -> Bool
changed f (p, Just q) = f p && not (f q)
changed _ _ = True

touchPressed, toolPressed, stylusPressed, stylus2Pressed :: (Pen, Maybe Pen) -> Bool
touchReleased, toolReleased, stylusReleased, stylus2Released :: (Pen, Maybe Pen) -> Bool
touchPressed = changed _penTouch
toolPressed = changed _penTool
stylusPressed = changed _penStylus
stylus2Pressed = changed _penStylus2

touchReleased = changed (not . _penTouch)

toolReleased = changed (not . _penTool)

stylusReleased = changed (not . _penStylus)

stylus2Released = changed (not . _penStylus2)

{-
let dr = for_ (penHoversS `zip` (Nothing : map Just penHoversS)) \(p, mq) -> do
      let w = 8
      drawCircleV (p ^. _xy) (max 1 ((p ^. _z) * w)) =<< col
      for_ mq \q -> drawLineEx (p ^. _xy) (q ^. _xy) (max 1 ((p ^. _z) * w)) =<< col
dr
modifyIORef' draw \prev -> do
  prev
  dr
  -}

-- for dpPen
-- unless noPen $ do
--   p <- isMouseButtonPressed MouseButtonRight
--   when p do
--     -- I want lg to refer to a previous gap
--     lg <- readIORef llastGap
--     modifyIORef' lg not
--     writeIORef nframe (-1) -- forces redraw of everything
--   p <- isMouseButtonReleased MouseButtonLeft

--   when p $ do
--     ev <- atomicModifyIORef' penEv (mempty,)
--     r <- newIORef True
--     writeIORef llastGap =<< readIORef lastGap
--     writeIORef lastGap r
--     modifyIORef' penTrack ((Left r :< fmap Right ev) <>)
--     let dp = dpPen id 50 ev
--     modifyIORef' track (Left r :)

--   p <- isMouseButtonDown MouseButtonLeft <||> isMouseButtonPressed MouseButtonLeft
--   when p do
--     p <- getMousePosition
--     mq <- atomicModifyIORef' track (\ps -> (Right p : ps, ps ^? _head))
--     let newer :: (CLong, CLong) -> Pen -> Ordering
--         newer (s, us) p = compare (_penSec p) s <> compare (_penUSec p) us
--     lt <- readIORef lastTime
--     let pev = takeWhile ((/= LT) . newer lt) $ toList v_penEv
--     let mt = pev ^? _head . lensProduct penSec penUSec
--     for_ mt $ writeIORef lastTime

--     let wpeak = fromMaybe 100 $ listToMaybe $ sortOn negate (map _penP pev)
--     let w = max 1 $ min 8 $ fromIntegral wpeak / 1000
--     modifyIORef' draw \prev -> do
--       prev
--       case mq of
--         Just (Right q) | qd q p > 1e-3 -> drawLineEx q p (min (distance p q) w) =<< col
--         Just (Left v) -> do
--           b <- readIORef v
--           when b $ void colPop
--         _ -> drawCircleV p w =<< col
--     join (readIORef draw)
--     resetPalette

main :: IO ()
main = do
  args@GreggEntry2 {..} <- Args.getArgs
  disablePenMouse
  con <- initGreggDb db
  let ?con = con
      ?args = args
  $(declareStaticsFor [|mainLoop|])

inRectangle :: Rectangle -> V2 Float -> Bool
inRectangle (Rectangle x y w h) (V2 x' y') =
  x' >= x && x' <= x + w && y' >= y && y' <= y + h

(<||>), (<&&>) :: IO Bool -> IO Bool -> IO Bool
(<||>) = liftA2 (||)
(<&&>) = liftA2 (&&)

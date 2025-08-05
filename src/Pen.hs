module Pen where

import Conduit
import Control.Concurrent
import Control.Exception
import Control.Lens
import Data.ByteString.Unsafe
import Data.Char
import qualified Data.Conduit.List as C
import Data.Foldable
import Data.Function (on)
import Data.IORef
import Data.List
import qualified Data.List.NonEmpty as NE
import Data.Maybe
import Data.Sequence (Seq)
import Data.Serialize
import Data.Traversable
import Foreign
import Foreign.C
import Foreign.Storable.Generic
import GHC.Generics
import HGeometry (PointF (Point))
import HGeometry.Ext
import HGeometry.PolyLine
import HGeometry.PolyLine.Simplification.DouglasPeucker
import Linear
import System.IO
import System.Posix.Signals
import System.Process
import Text.Regex.Applicative
import Text.Regex.Applicative.Common
import Text.Show.Pretty

-- * Public

-- ** IO

-- | The default device (XP-PEN_G430S) used if let ?dev = "" in xpPenThread
dev0 = "/dev/input/by-id/usb-XP-PEN_G430S-if01-event-mouse"

-- | process events from the selected input device `?dev`,
-- You may need to add yourself to the input group to avoid permissions issues.
-- Multiple InputEvents with the same timestamp are
-- grouped together into a single Pen. The output [Pen] has newest first.
xpPenThread :: (?dev :: String) => IO (IORef (Seq Pen), ThreadId)
xpPenThread = do
  penEv <- newIORef mempty
  tid <- forkIO $ runResourceT $ runConduit $ pipeline penEv
  return (penEv, tid)

-- | run evtest and extract (code, min, max, Maybe resolution)
--
-- let ?dev = "" in evtestRange uses the default device 'dev0'
evtestRange ::
  (?dev :: String) =>
  -- \ microseconds to wait for evtest to print "Testing ... (interrupt to exit)"
  Maybe Int ->
  IO (Maybe PenRg)

-- ** Manipulating Pen

-- | Pen state: time, x, y, pressure, and 4 buttons
--
-- The buttons are True when pressed and False when released.
--
-- * `penTool` is True when the pen is close to the tablet
--
-- * `penTouch` is True when the pen is touching the tablet (can read a pressure)
--
-- * `penStylus` is the lower/left click button
--
-- * `penStylus2` is the upper/right click button
data Pen = Pen
  { _penSec, _penUSec :: CLong,
    _penX, _penY, _penP :: Int32,
    _penTool, _penTouch, _penStylus, _penStylus2 :: Bool
  }
  deriving (Show, Generic)

-- | turn a Pen into a V4 Float of (x,y,p,t), scaling the x,y,p values to [0,1],
-- and t remains in seconds.
--
-- Note this is an illegal lens like 'penVec', unless
-- equality of the float is only up to an epsilon around 1e-4 or 5e-5.
-- ie. 1/(max-min).
scalePen :: PenRg -> Lens' Pen (V4 Float)

-- | access (x,y,p) as Float, without scaling
--
-- It's an illegal lens if the fractional parts count.
-- For example `pen == pen & penVec +~ 0.3`, is True
-- because the extra 0.3 is removed with 'round'.
penVec :: Lens' Pen (V3 Float)
penVec =
  lens
    (\Pen {..} -> fromIntegral <$> V3 _penX _penY _penP)
    ( \Pen {..} (V3 x y p) ->
        Pen {_penX = round x, _penY = round y, _penP = round p, ..}
    )

-- ** Manipulating Pen

-- | `dpPen f d ps` applies 'douglasPeucker' to [Pen]: this removes extra
-- elements that are not farther than d away in `f (x,y,pressure)` space
--
-- `dpPen (view _xy) d ps` for example ignores pressure
dpPen ::
  (_) =>
  (V3 Float -> v Float) ->
  Float ->
  f Pen ->
  [Pen]
dpPen f d xs | [] <- drop 5 (toList xs) = toList xs
dpPen f d xs =
  map _extra $
    toList $
      douglasPeucker d $
        polyLineFromPoints @(PolyLine _) $
          NE.fromList $
            toList $
              fmap (\x -> Point (f (view penVec x)) :+ x) xs

-- | Same as `dpPen` except it runs on chunks that have a common button state,
-- so that button presses cannot be lost.
dpPen2 :: (_) => (V3 Float -> v Float) -> Float -> f Pen -> [Pen]
dpPen2 f d = concatMap (dpPen f d) . groupOn allButtons . toList

uniqOn :: (Eq b) => (a -> b) -> [a] -> [a]
uniqOn f = map head . groupOn f

-- | douglasPeucker on something that can produce a V2/V3 etc. Float
-- duplicated points or something cause problems this returns the original
dpVec :: (_) => (a -> v Float) -> Float -> [a] -> IO [a]
dpVec _ _ [] = return []
dpVec _ _ (x : xs) | [] <- drop 4 $ filter (x /=) xs = return [x]
dpVec f d xs =
  evaluate (map _extra $ toList $ douglasPeucker d $ polyLineFromPoints @(PolyLine _) $ NE.fromList [Point (f x) :+ x | x <- xs])
    `catch` \(SomeException e) -> do
      print (map f xs, e)
      return xs

groupOn :: (Eq b) => (a -> b) -> [a] -> [[a]]
groupOn f = groupBy (on (==) f)

-- * Internals

allButtons Pen {..} = [_penTool, _penTouch, _penStylus, _penStylus2]

-- | this is the raw data that comes out of
--
-- > /dev/input/by-id/usb-XP-PEN_G430S-if01-event-mouse
--
-- for example see the source of evtest
data InputEvent = InputEvent
  { inputEventSec, inputEventUSec :: CLong,
    eventType, eventCode :: Word16,
    eventValue :: Int32
  }
  deriving (Show, Generic)

instance GStorable InputEvent

-- ** axes codes

codeX = 0

codeY = 1

codeP = 24

-- ** button codes

codeTOOL = 320

codeTOUCH = 330

codeSTYLUS = 331

codeSTYLUS2 = 332

-- ** extract axes and buttons from InputEvent

-- $patterns
--
-- Using the above codes, these patterns match the corresponding InputEvent,
-- yielding the Bool or Int32 value that will go into 'Pen'

pattern ABSX value <- InputEvent _ _ 3 ((codeX ==) -> True) value

pattern ABSY value <- InputEvent _ _ 3 ((codeY ==) -> True) value

pattern ABSP value <- InputEvent _ _ 3 ((codeP ==) -> True) value

pattern KEYTOOL b <- InputEvent _ _ 1 ((codeTOOL ==) -> True) ((/= 0) -> b)

pattern KEYTOUCH b <- InputEvent _ _ 1 ((codeTOUCH ==) -> True) ((/= 0) -> b)

pattern KEYSTYLUS b <- InputEvent _ _ 1 ((codeSTYLUS ==) -> True) ((/= 0) -> b)

pattern KEYSTYLUS2 b <- InputEvent _ _ 1 ((codeSTYLUS2 ==) -> True) ((/= 0) -> b)

-- | Updates the pen coordinates (time, and one of x,y or pressure), or 4 "buttons"
updatePen :: InputEvent -> Pen -> Maybe Pen
updatePen e@InputEvent {..} p = case e of
  ABSX x -> Just $ p {_penX = x, _penSec = inputEventSec, _penUSec = inputEventUSec}
  ABSY y -> Just $ p {_penY = y, _penSec = inputEventSec, _penUSec = inputEventUSec}
  ABSP r -> Just $ p {_penP = r, _penSec = inputEventSec, _penUSec = inputEventUSec}
  KEYTOOL b -> Just $ p {_penTool = b, _penSec = inputEventSec, _penUSec = inputEventUSec}
  KEYTOUCH b -> Just $ p {_penTouch = b, _penSec = inputEventSec, _penUSec = inputEventUSec}
  KEYSTYLUS b -> Just $ p {_penStylus = b, _penSec = inputEventSec, _penUSec = inputEventUSec}
  KEYSTYLUS2 b -> Just $ p {_penStylus2 = b, _penSec = inputEventSec, _penUSec = inputEventUSec}
  _ -> Nothing

instance Serialize Pen

deriving instance Generic CLong

instance Serialize CLong

pipeline penEv =
  sourceFile (if null ?dev then dev0 else ?dev)
    .| chunksOfCE (sizeOf (undefined :: InputEvent))
    .| mapMC (\bs -> liftIO $ unsafeUseAsCString bs (peek @InputEvent . castPtr))
    .| concatMapAccumC
      ( \e p ->
          let p' = updatePen e p
           in (fromMaybe p p', maybeToList p')
      )
      (Pen 0 0 0 0 0 False False False False)
    .| C.groupOn (\Pen {..} -> (_penSec, _penUSec))
    .| mapMC
      ( \e -> liftIO $ atomicModifyIORef' penEv (\x -> (NE.last e :< x, ()))
      )
    .| sinkNull

-- | pen range and resolution
--
-- Given that evtest is installed, and outputs something like:
--
-- > $ evtest /dev/input/by-id/usb-XP-PEN_G430S-if01-event-mouse
-- > Input driver version is 1.0.1
-- > Input device ID: bus 0x3 vendor 0x28bd product 0x75 version 0x100
-- > Input device name: "XP-PEN G430S Pen"
-- > Supported events:
-- >   Event type 0 (EV_SYN)
-- >   Event type 1 (EV_KEY)
-- >     Event code 320 (BTN_TOOL_PEN)
-- >     Event code 330 (BTN_TOUCH)
-- >     Event code 331 (BTN_STYLUS)
-- >     Event code 332 (BTN_STYLUS2)
-- >   Event type 3 (EV_ABS)
-- >     Event code 0 (ABS_X)
-- >       Value   6758
-- >       Min        0
-- >       Max    20320
-- >       Resolution     200
-- >     Event code 1 (ABS_Y)
-- >       Value   6311
-- >       Min        0
-- >       Max    15240
-- >       Resolution     200
-- >     Event code 24 (ABS_PRESSURE)
-- >       Value      0
-- >       Min        0
-- >       Max     8191
--
-- >>> evtestRange (Just 10000) "/dev/input/by-id/usb-XP-PEN_G430S-if01-event-mouse"
-- > Just
-- >   PenRg
-- >     { _penRgX =
-- >         RangeResolution
-- >           { rangeMin = 0 , rangeMax = 20320 , rangeResolution = Just 200 }
-- >     , _penRgY =
-- >         RangeResolution
-- >           { rangeMin = 0 , rangeMax = 15240 , rangeResolution = Just 200 }
-- >     , _penRgP =
-- >         RangeResolution
-- >           { rangeMin = 0 , rangeMax = 8191 , rangeResolution = Nothing }
-- >     }
data PenRg = PenRg {_penRgX, _penRgY, _penRgP :: RangeResolution}
  deriving (Show)

data RangeResolution = RangeResolution
  { rangeMin, rangeMax :: Int32,
    rangeResolution :: Maybe Int32
  }
  deriving (Show)

scalePen (PenRg x y p) f pen@Pen {..} = restore <$> f (V4 (sc x _penX) (sc y _penY) (sc p _penP) time)
  where
    -- special case a==0?
    sc (RangeResolution a b _) x = (fromIntegral x - fromIntegral a) / fromIntegral (b - a)
    unsc (RangeResolution a b _) x = round $ fromIntegral a + x * fromIntegral (b - a)

    restore (V4 fx fy fp time) = pen {_penX = unsc x fx, _penY = unsc y fy, _penP = unsc p fp}

    time = fromIntegral _penSec + fromIntegral _penUSec / 1e6

evtestRange usTimeout = do
  -- Create a pipe to capture the output of evtest
  (Just hin, Just hout, Just herr, ph) <-
    createProcess
      (proc "evtest" [if null ?dev then dev0 else ?dev])
        { std_in = CreatePipe,
          std_out = CreatePipe,
          std_err = CreatePipe
        }

  ls <- newChan
  -- Create a thread to monitor the output
  -- should I also kill the thread after a timeout?
  let monitorThread = do
        let loop = do
              line <- hGetLine hout
              writeChan ls (Just line)
              if "Testing ... (interrupt to exit)" `isInfixOf` line
                then do
                  -- Send SIGINT to the process
                  terminateProcess ph
                  writeChan ls Nothing
                else loop
        loop

  -- Run the monitor thread
  monitorThreadId <- forkIO monitorThread
  mtimeoutThreadId <- for usTimeout $ \timeout -> forkIO $ do
    threadDelay timeout
    killThread monitorThreadId
    terminateProcess ph
    writeChan ls Nothing

  -- Wait for the process to complete
  _ <- waitForProcess ph

  -- Kill the monitor thread
  killThread monitorThreadId
  traverse_ killThread mtimeoutThreadId

  output <-
    let go = do
          v <- readChan ls
          maybe (return []) (\x -> (x :) <$> go) v
     in go

  -- TODO break this out for testing purposes?
  let line re = fst <$> msym (findLongestPrefix (ss *> re))
      ss = many (sym ' ')
  let -- match 5 successive lines which have the right labels,
      -- and return the decimal values that follow.
      regex :: RE String (Word16, RangeResolution)
      regex =
        (\a b c d -> (a, RangeResolution b c d))
          <$> line (string "Event code" *> ss *> decimal)
          <* line anySym -- skip Value
          <*> line (string "Min" *> ss *> decimal)
          <*> line (string "Max" *> ss *> decimal)
          <*> line (optional (string "Resolution" *> ss *> decimal))

      pack :: [(Word16, RangeResolution)] -> Maybe PenRg
      pack rg = PenRg <$> lookup codeX rg <*> lookup codeY rg <*> lookup codeP rg

  return $ pack $ unfoldr (findShortestPrefix (many anySym *> regex)) output

makeLenses ''Pen

subtractingTime :: Pen -> Iso' Pen Pen
subtractingTime pen0 = iso (subtractTime pen0) (addTime pen0)

subtractTime :: Pen -> Pen -> Pen
subtractTime pen0 pen = pen & penSec -~ _penSec pen0 & penUSec -~ _penUSec pen0

addTime :: Pen -> Pen -> Pen
addTime pen0 pen = pen & penSec +~ _penSec pen0 & penUSec +~ _penUSec pen0

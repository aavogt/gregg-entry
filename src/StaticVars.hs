{- ORMOLU_DISABLE -}
{- |

Write this:

@
  {-# LANGUAGE ImplicitParams, TemplateHaskell #-}
  import Data.IORef
  import Control.Monad
  import StaticVars

  -- extra argument instead of -XNoMonomorphismRestriction
  mainLoop () = do
    let v = $(static [| 2 |])
    print =<< readIORef v
    modifyIORef v (+1)
    v <- readIORef v
    when (v < 10) $ mainLoop ()

  main = do
    $(declareStaticsFor [| mainLoop () |])
@

Instead of:

@
import Data.IORef
import Control.Monad

mainLoop = do
  print =<< readIORef ?v
  modifyIORef ?v (+1)
  v <- readIORef ?v
  when (v < 10) mainLoop

main = do
  v <- newIORef 2
  let ?v = v in mainLoop
@

which looks worse in the small example, but consider how when there are many IORefs, `?v`
must be a long name and ?v has to be added to main.

But having ?v is convenient because all implicit parameters could be IORefs and whenever a value
is known it shares the same name except for the `?`. I can still do that with $(static v)

how will this interact with arrowoppp?

vsx will be *x with static lifetime

I would have preferred *?x
-}
{- ORMOLU_ENABLE -}
module StaticVars where

import Control.Monad.IO.Class
import Data.IORef
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (unTypeQ)
import System.IO.Unsafe (unsafePerformIO)

staticVarsPrefix = "s"

{-# NOINLINE varInits #-}
varInits :: IORef [ExpQ]
varInits = unsafePerformIO $ newIORef []

-- | `$(static x)` is an implicit parameter that refers to an IORef
-- initialized with `x`. Usually `x` will be a template haskell quote
-- such as `[| "initial value stored in the IORef" |]`
--
-- complains about unbound implicit parameter when typechecking
-- static :: Code Q t -> Code Q (IORef t)
-- static = unsafeCodeCoerce . static_ . unTypeCode
static :: ExpQ -> ExpQ
static v0 = staticIO [|return $v0|]

-- | `staticIO :: Code Q (IO a) -> Code Q (IORef a)`
--
-- differs from 'static' in that it runs the an IO action to initialize the IORef
staticIO :: ExpQ -> ExpQ
staticIO v0 = do
  n <- liftIO $ do
    modifyIORef varInits (v0 :)
    length <$> readIORef varInits
  [|
    $(implicitParamVarE (staticVarsPrefix ++ show n))
      `asTypeOf` (undefined :: IO a -> IORef a) $v0
    |]

-- | \$(declareStaticsFor [| mainLoop |])
-- put this at the bottom: if you have $(static _) before and after,
-- two distinct variables will get the same name.
declareStaticsFor :: ExpQ -> ExpQ
declareStaticsFor mainLoop = do
  vs <- liftIO $ readIORef varInits

  liftIO $ writeIORef varInits []
  -- lsp ends up with v17 otherwise.
  -- But this creates a bug that can be avoided by calling declareStaticsFor
  -- at the bottom of main.

  -- p1 <- newIORef v1
  (doBody, ps) <-
    unzip
      <$> sequence
        [ do
            p <- newName "p"
            return (bindS (varP p) [|newIORef =<< $v|], p)
          | v <- reverse vs
        ]
  -- let ?v1 = p1 in mainLoop
  let letES =
        [ noBindS $
            letE
              [ implicitParamBindD (staticVarsPrefix ++ show i) (varE p)
                | (p, i) <- ps `zip` [1 ..]
              ]
              mainLoop
        ]
  doE $ doBody ++ letES

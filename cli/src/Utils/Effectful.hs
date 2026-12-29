{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Specialized utilities for effectful that aren't general enough to include
-- in my prelude directly
module Utils.Effectful where

import Control.Lens
import Effect.Input
import Effectful.Reader.Dynamic (Reader (..))
import Effectful.Reader.Static qualified as SR
import Effectful.State.Dynamic
import MyPrelude hiding (Reader, ask)
import Utils.Testing

applyInput2Of ::
  forall i env effs a b.
  (Input env :> effs) =>
  Lens' env i ->
  (i -> b -> Eff effs a) ->
  b ->
  Eff effs a
applyInput2Of l f b = input @env >>= flip f b . view l

-- | Interpret a 'Reader' in terms of an ambient 'State' effect, reading the
-- value through the provided getter. 'Local' is supported by tracking the
-- stack of modifier functions in a private static reader; it modifies the
-- value produced by 'Ask' without touching the underlying state.
subsumeReaderState ::
  forall x i r. (State x :> r) => (x -> i) -> Eff (Reader i : r) ~> Eff r
subsumeReaderState getter =
  reinterpret (SR.runReader (id :: i -> i)) \env -> \case
    Ask -> do
      modifier <- SR.ask @(i -> i)
      modifier . getter <$> get @x
    Local f m ->
      localSeqUnlift env \unlift -> SR.local @(i -> i) (f .) (unlift m)

-- | Run a 'State' effect backed by an 'IORef'.
runStateIORef ::
  (IOE :> r) =>
  IORef s ->
  Eff (State s : r) a ->
  Eff r a
runStateIORef ref = interpret \_ -> \case
  Get -> readIORef ref
  Put s -> writeIORef ref s
  State f -> do
    s <- readIORef ref
    let (a, s') = f s
    writeIORef ref s'
    pure a
  -- Only the deprecated StateM is left. Naming it is a warning, and so is each
  -- use of stateM and modifyM, which alone send it.
  _ -> error "runStateIORef: use get and put instead of stateM and modifyM"

runStateInputIORefOf ::
  forall s env r a.
  (Members [Input env, IOE] r) =>
  Lens' env (IORef s) ->
  Eff (State s : r) a ->
  Eff r a
runStateInputIORefOf l = applyInput2Of l runStateIORef

-- | even after modifying the state variable used to initialize the Input
-- the input should be the original value; i.e. the initialization action
-- should not be called multiple times
unit_runInputConstM_alwaysSame :: Assertion
unit_runInputConstM_alwaysSame =
  (runPureEff . runStateLocal @Int 0 . runInputConstM initAction) action
    @=? (0, 0)
  where
    initAction :: (State Int :> r) => Eff r Int
    initAction = get @Int
    action :: (Members [State Int, Input Int] r) => Eff r Int
    action = do
      orig <- input @Int
      modify @Int (+ 1)
      newInput <- input @Int
      put @Int newInput
      pure orig

module CHSH.Explore where

import CHSH.Util
import CHSH.Experiment

import Control.Monad.Identity
import Control.Monad.State.Strict
import Control.Monad.Reader












instance TrialModel Identity where
  localA _ = pure Plus
  localB _ = pure Plus

chshId :: Int
chshId = chshOf (\a b -> trialValue (runIdentity (jointAB a b)))












data Shared = Shared { lastASetting :: Maybe ASetting }

instance TrialModel (State Shared) where
  localA a = do
    modify' (\s -> s { lastASetting = Just a })
    pure Minus
  localB b = do
    ma <- gets lastASetting
    pure $ case (ma, b) of
      (Just A1, B1) -> Plus
      _             -> Minus

chshST :: Int
chshST = chshOf (\a b -> trialValue (evalState (jointAB a b) (Shared Nothing)))









newtype Clocked a = Clocked { unClocked :: Reader Int a }
  deriving (Functor, Applicative, Monad, MonadReader Int)

instance TrialModel Clocked where
  localA _ = pure Plus
  localB _ = do
    i <- ask
    pure $ if i `mod` 4 == 3 then Minus else Plus


runTrialCI, runTrialCZ :: Applicative e => RunTrial e Clocked
runTrialCI (Clocked r) = ReaderT (\i -> pure (runReader r i))
runTrialCZ (Clocked r) = ReaderT (\_ -> pure (runReader r 0))

test3CI, test3CZ :: Double
test3CI = runIdentity (chsh 20000 fixedSchedule runTrialCI)
test3CZ = runIdentity (chsh 20000 fixedSchedule runTrialCZ)

test3RCI, test3RCZ :: IO Double
test3RCI = chsh 20000 randomScheduleIO runTrialCI
test3RCZ = chsh 20000 randomScheduleIO runTrialCZ







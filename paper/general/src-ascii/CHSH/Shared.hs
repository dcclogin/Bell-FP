module CHSH.Shared where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import Control.Monad.State.Strict
import Control.Monad.Reader
import Control.Monad.Identity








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


runTrialState :: RunTrial Identity (State Shared)
runTrialState t = ReaderT (\_ -> Identity (evalState t (Shared Nothing)))

test2_fixed :: Double
test2_fixed = runIdentity (chsh 20000 fixedSchedule runTrialState)






reportShared_fixed :: Report
reportShared_fixed = runIdentity (chshReport 80000 fixedSchedule runTrialState)


module CHSH.BellTable where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import CHSH.LHV (Lambda(..), Sampler, uniformAll, uniformBlocks)

import Control.Monad.State
import Data.Functor.Identity (runIdentity)
















newtype BellHiddenState a = BellHiddenState { unBellHiddenState :: State Lambda a }
  deriving newtype (Functor, Applicative, Monad, MonadState Lambda)









instance TrialModel BellHiddenState where
  localA A0 = do
    x <- gets a0
    modify (\lam -> lam { b0 = x, b1 = flipWhen (rare (a1 lam) (b1 lam)) x })
    pure x
  localA A1 = do
    x <- gets a1
    modify (\lam -> lam { b0 = flipWhen (rare (a0 lam) (b0 lam)) x
                        , b1 = flipWhen (not (rare (a0 lam) (b1 lam))) x })
    pure x
  localB B0 = do
    y <- gets b0
    modify (\lam -> lam { a0 = y, a1 = flipWhen (rare (b1 lam) (a1 lam)) y })
    pure y
  localB B1 = do
    y <- gets b1
    modify (\lam -> lam { a0 = flipWhen (rare (b0 lam) (a0 lam)) y
                        , a1 = flipWhen (not (rare (b0 lam) (a1 lam))) y })
    pure y


rare :: Outcome -> Outcome -> Bool
rare u v = u == Minus && v == Minus

flipWhen :: Bool -> Outcome -> Outcome
flipWhen c x = if c then flipOutcome x else x





runTrialBellHiddenState :: Functor e => Sampler e -> RunTrial e BellHiddenState
runTrialBellHiddenState samp (BellHiddenState s) = evalState s <$> samp




reportBellHiddenState_blocks_fixed :: Report
reportBellHiddenState_blocks_fixed =
  runIdentity (chshReport 80000 fixedSchedule (runTrialBellHiddenState uniformBlocks))



reportBellHiddenState_uniform_random :: IO Report
reportBellHiddenState_uniform_random =
  seeded 15 (chshReport 80000 randomScheduleIO (runTrialBellHiddenState uniformAll))


reportBellHiddenState_uniform_fixed :: Report
reportBellHiddenState_uniform_fixed =
  runIdentity (chshReport 80000 fixedSchedule (runTrialBellHiddenState uniformAll))






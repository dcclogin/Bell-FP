module CHSH.PRState where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import CHSH.LHV (Lambda(..), Sampler, uniformAll, plus2)

import Control.Monad.State







newtype PRHiddenState a = PRHiddenState { unPRHiddenState :: State Lambda a }
  deriving newtype (Functor, Applicative, Monad, MonadState Lambda)








instance TrialModel PRHiddenState where
  localA A0 = do
    x <- gets a0
    modify (\lam -> lam { b0 = x, b1 = x })
    pure x
  localA A1 = do
    x <- gets a1
    modify (\lam -> lam { b0 = x, b1 = flipOutcome x })
    pure x
  localB B0 = do
    y <- gets b0
    modify (\lam -> lam { a0 = y, a1 = y })
    pure y
  localB B1 = do
    y <- gets b1
    modify (\lam -> lam { a0 = y, a1 = flipOutcome y })
    pure y





runTrialPRHiddenState :: Functor e => Sampler e -> RunTrial e PRHiddenState
runTrialPRHiddenState samp (PRHiddenState s) = evalState s <$> samp




testPRHiddenState :: Int -> Sampler IO -> Scheduler IO -> IO Double
testPRHiddenState n samp sched =
  chsh n sched (runTrialPRHiddenState samp)

testPRHiddenState_fixed :: Int -> Sampler IO -> IO Double
testPRHiddenState_fixed n samp =
  testPRHiddenState n samp fixedSchedule

testPRHiddenState_random :: Int -> Sampler IO -> IO Double
testPRHiddenState_random n samp =
  testPRHiddenState n samp randomScheduleIO

testPRHiddenState_uniform_fixed :: IO Double
testPRHiddenState_uniform_fixed =
  testPRHiddenState 20000 uniformAll fixedSchedule


testPRHiddenState_uniform_random :: IO Double
testPRHiddenState_uniform_random =
  testPRHiddenState 20000 uniformAll randomScheduleIO






reportPRHiddenState_uniform_fixed :: IO Report
reportPRHiddenState_uniform_fixed =
  chshReport 80000 fixedSchedule (runTrialPRHiddenState uniformAll)




reportPRHiddenState_uniform_random :: IO Report
reportPRHiddenState_uniform_random =
  seeded 11 (chshReport 80000 randomScheduleIO (runTrialPRHiddenState uniformAll))


reportPRHiddenState_plus2_fixed :: IO Report
reportPRHiddenState_plus2_fixed =
  chshReport 80000 fixedSchedule (runTrialPRHiddenState plus2)



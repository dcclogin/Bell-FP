module CHSH.PR where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling

import Control.Applicative (liftA2)
import Control.Monad.IO.Class
import Control.Monad.Reader (ReaderT(..))











newtype PR a = PR { unPR :: IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance TrialModel PR where


  localA _ = PR randomOutcome
  localB _ = PR randomOutcome




  jointAB a b = liftA2 (,) (localA a) (localB b) `suchThat` prConstraint a b





prConstraint :: ASetting -> BSetting -> (Outcome, Outcome) -> Bool
prConstraint a b (x, y) = (x /= y) == (a == A1 && b == B1)


suchThat :: Monad m => m r -> (r -> Bool) -> m r
suchThat m p = do
  r <- m
  if p r then pure r else m `suchThat` p





runTrialPR :: RunTrial IO PR
runTrialPR (PR ioa) = ReaderT (\_ -> ioa)





testPR_fixed :: IO Double
testPR_fixed = chsh 20000 fixedSchedule runTrialPR

testPR_random :: IO Double
testPR_random = chsh 20000 randomScheduleIO runTrialPR






reportPR_fixed :: IO Report
reportPR_fixed = seeded 7 (chshReport 80000 fixedSchedule runTrialPR)


reportPR_random :: IO Report
reportPR_random = seeded 8 (chshReport 80000 randomScheduleIO runTrialPR)


module CHSH.Clocked where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import Control.Monad.Reader
import Control.Monad.Identity





newtype Clocked a = Clocked { unClocked :: Reader Int a }
  deriving (Functor, Applicative, Monad, MonadReader Int)

instance TrialModel Clocked where
  localA _ = pure Plus
  localB _ = do
    i <- ask
    pure $ if i `mod` 4 == 3 then Minus else Plus


runTrialClockLoose :: Applicative e => RunTrial e Clocked
runTrialClockLoose (Clocked r) = ReaderT (\i -> pure (runReader r i))


runTrialClockTight :: Applicative e => RunTrial e Clocked
runTrialClockTight (Clocked r) = ReaderT (\_ -> pure (runReader r 0))

test3_loophole_open :: Double
test3_loophole_open =
  runIdentity (chsh 20000 fixedSchedule runTrialClockLoose)


test3_loophole_closed :: Double
test3_loophole_closed =
  runIdentity (chsh 20000 fixedSchedule runTrialClockTight)


test3_random_loophole_open :: IO Double
test3_random_loophole_open =
  chsh 20000 randomScheduleIO runTrialClockLoose


test3_random_loophole_closed :: IO Double
test3_random_loophole_closed =
  chsh 20000 randomScheduleIO runTrialClockTight








report3_loophole_open :: Report
report3_loophole_open =
  runIdentity (chshReport 80000 fixedSchedule runTrialClockLoose)



report3_loophole_closed :: Report
report3_loophole_closed =
  runIdentity (chshReport 80000 fixedSchedule runTrialClockTight)


report3_random_loophole_open :: IO Report
report3_random_loophole_open =
  seeded 2 (chshReport 80000 randomScheduleIO runTrialClockLoose)


report3_random_loophole_closed :: IO Report
report3_random_loophole_closed =
  seeded 3 (chshReport 80000 randomScheduleIO runTrialClockTight)




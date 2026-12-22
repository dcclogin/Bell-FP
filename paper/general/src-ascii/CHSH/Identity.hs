module CHSH.Identity where

import CHSH.Util
import CHSH.Experiment
import Control.Monad.Identity
import Control.Monad.Reader





instance TrialModel Identity where
  localA a = if a == A0 then pure Plus else pure Minus
  localB b = if b == B0 then pure Minus else pure Plus



liftIdentity :: Applicative e => RunTrial e Identity
liftIdentity ta = ReaderT (\_ -> pure (runIdentity ta))

testIdentity_fixed :: Double
testIdentity_fixed = runIdentity (chsh 20000 fixedSchedule liftIdentity)


testIdentity_random :: IO Double
testIdentity_random = chsh 20000 randomScheduleIO liftIdentity


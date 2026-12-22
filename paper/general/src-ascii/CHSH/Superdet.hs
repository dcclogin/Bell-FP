module CHSH.Superdet where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import CHSH.LHV (Lambda(..), LHV, Sampler, plus2, runTrialLHV)

import Control.Monad.Identity
import Control.Monad.IO.Class (liftIO)













type BadSampler e = Context -> Exp e Lambda





runTrialSuperdet :: Functor e => BadSampler e -> Context -> RunTrial e LHV
runTrialSuperdet bad s = runTrialLHV (bad s)


chshSuperdet
  :: Monad e
  => Int
  -> Scheduler e
  -> BadSampler e
  -> e Double
chshSuperdet n sched bad =
  chshOf . correlator . empirical <$> experiment n (trial sched (runTrialSuperdet bad))


reportSuperdet
  :: Monad e
  => Int
  -> Scheduler e
  -> BadSampler e
  -> e Report
reportSuperdet n sched bad = report n (trial sched (runTrialSuperdet bad))






cheatLam :: Applicative e => BadSampler e
cheatLam (a,b) =
  pure $ case (a,b) of
    (A1,B1) -> Lambda Plus Plus Plus Minus
    _       -> Lambda Plus Plus Plus Plus


legalAllPlus :: Applicative e => BadSampler e
legalAllPlus _ = plus2






cheatNS :: BadSampler IO
cheatNS (a, b) = liftIO $ do
  r <- randomOutcome
  let y = if a == A1 && b == B1 then flipOutcome r else r
  pure (Lambda r r y y)






peek :: Monad e => Scheduler e -> BadSampler e -> Sampler e
peek sched bad = sched >>= bad












testSuperdet_fixed :: Double
testSuperdet_fixed =
  runIdentity (chshSuperdet 20000 fixedSchedule cheatLam)


testSuperdet_random :: IO Double
testSuperdet_random =
  chshSuperdet 20000 randomScheduleIO cheatLam


testSuperdet_control :: Double
testSuperdet_control =
  runIdentity (chshSuperdet 20000 fixedSchedule legalAllPlus)





reportSuperdet_fixed :: Report
reportSuperdet_fixed = runIdentity (reportSuperdet 80000 fixedSchedule cheatLam)



reportSuperdet_random :: IO Report
reportSuperdet_random = seeded 4 (reportSuperdet 80000 randomScheduleIO cheatLam)


reportSuperdet_control :: Report
reportSuperdet_control = runIdentity (reportSuperdet 80000 fixedSchedule legalAllPlus)


reportSuperdet_cheatNS :: IO Report
reportSuperdet_cheatNS = seeded 10 (reportSuperdet 80000 randomScheduleIO cheatNS)


reportPeek_fixed :: Report
reportPeek_fixed =
  runIdentity (chshReport 80000 fixedSchedule (runTrialLHV (peek fixedSchedule cheatLam)))


reportPeek_random :: IO Report
reportPeek_random =
  seeded 4 (chshReport 80000 randomScheduleIO (runTrialLHV (peek randomScheduleIO cheatLam)))


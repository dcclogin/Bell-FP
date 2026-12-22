


module Examples where

import CHSH.Experiment
import CHSH.LHV (LHV (..), Lambda, Sampler)
import CHSH.Superdet (BadSampler)

import Control.Applicative (liftA2)
import Control.Monad.Reader (runReader)





independent :: Monad e => Scheduler e -> Sampler e -> Exp e (Context, Lambda)
independent sched samp = liftA2 (,) sched samp


dependent :: Monad e => Scheduler e -> BadSampler e -> Exp e (Context, Lambda)
dependent sched bad = sched >>= \s -> (,) s <$> bad s







trialFrom :: Monad e => Exp e (Context, Lambda) -> Exp e Record
trialFrom draw = do
  ((a, b), lam) <- draw
  let (x, y) = runReader (unLHV (jointAB a b)) lam
  pure (Record a b x y)

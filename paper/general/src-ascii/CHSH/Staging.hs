module CHSH.Staging where

import CHSH.Util
import CHSH.Experiment
import CHSH.LHV (Lambda(..), Sampler)
import CHSH.Quantum (Quantum(..), Source, Vector, nonlocalA, nonlocalB)
import CHSH.PRState (PRHiddenState(..))
import CHSH.BellTable (BellHiddenState(..))

import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader (ReaderT(..))
import Control.Monad.State (MonadState, State, StateT, evalState, evalStateT, gets)
















newtype Collapsing a = Collapsing (StateT Vector IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadState Vector)

instance TrialModel Collapsing where
  localA a = Collapsing (unQuantum (nonlocalA a))
  localB b = Collapsing (unQuantum (nonlocalB b))


runTrialCollapsing :: Source -> RunTrial IO Collapsing
runTrialCollapsing psi (Collapsing m) = ReaderT (\_ -> evalStateT m psi)









readA :: MonadState Lambda m => ASetting -> m Outcome
readA A0 = gets a0
readA A1 = gets a1

readB :: MonadState Lambda m => BSetting -> m Outcome
readB B0 = gets b0
readB B1 = gets b1

newtype ReadOnlyPR a = ReadOnlyPR (State Lambda a)
  deriving newtype (Functor, Applicative, Monad, MonadState Lambda)

instance TrialModel ReadOnlyPR where
  localA = readA
  localB = readB
  jointAB a b = ReadOnlyPR (unPRHiddenState (jointAB a b))

runTrialReadOnlyPR :: Functor e => Sampler e -> RunTrial e ReadOnlyPR
runTrialReadOnlyPR samp (ReadOnlyPR s) = evalState s <$> samp

newtype ReadOnlyBell a = ReadOnlyBell (State Lambda a)
  deriving newtype (Functor, Applicative, Monad, MonadState Lambda)

instance TrialModel ReadOnlyBell where
  localA = readA
  localB = readB
  jointAB a b = ReadOnlyBell (unBellHiddenState (jointAB a b))

runTrialReadOnlyBell :: Functor e => Sampler e -> RunTrial e ReadOnlyBell
runTrialReadOnlyBell samp (ReadOnlyBell s) = evalState s <$> samp

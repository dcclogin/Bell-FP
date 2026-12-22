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

------------------------------------------------------------
-- The same boxes, staged the other way. In a state monad, liftA2 runs
-- its two computations in turn, in the default jointAB as in an
-- override; and a membrane runs each trial from a fresh state and drops
-- the state in which the trial ends, so a write that nothing reads
-- afterwards changes nothing. Whether a write sits in a local response
-- or in an overridden jointAB therefore changes no run, and decides
-- neither property. What makes the quantum boxes local and not factored,
-- and the boxes with a hidden state factored and not local, is what
-- their writes carry (Section 5.3 of the paper).

-- The quantum boxes, with local responses that collapse the state and
-- the default jointAB, which is then the override of CHSH.Quantum. Run
-- on its own, nonlocalA a flips the same coin as localA a, and its
-- collapse is dropped. The runs are those of CHSH.Quantum, draw for draw.
newtype Collapsing a = Collapsing (StateT Vector IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadState Vector)

instance TrialModel Collapsing where
  localA a = Collapsing (unQuantum (nonlocalA a))
  localB b = Collapsing (unQuantum (nonlocalB b))

-- the membrane of CHSH.Quantum
runTrialCollapsing :: Source -> RunTrial IO Collapsing
runTrialCollapsing psi (Collapsing m) = ReaderT (\_ -> evalStateT m psi)

------------------------------------------------------------
-- The boxes with a hidden state, with local responses that only read
-- their entry of λ, as in CHSH.LHV, and a jointAB that pairs the
-- computations that read and write: the local responses of CHSH.PRState
-- and CHSH.BellTable, in the order of their default. The runs are those
-- of CHSH.PRState and CHSH.BellTable, draw for draw.

-- the entry of λ for a setting, read and not written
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

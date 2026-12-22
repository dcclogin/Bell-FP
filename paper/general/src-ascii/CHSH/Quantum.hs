module CHSH.Quantum where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling

import Control.Applicative (liftA2)
import Control.Monad.IO.Class
import Control.Monad.Reader (ReaderT(..))
import Control.Monad.State (MonadState, StateT, evalStateT, get, modify)
import System.Random (randomRIO)









type Vector = [Double]
type Matrix = [[Double]]






infixr 6 <|
infixr 7 |>
infixl 8 ><

(<|) :: Vector -> Vector -> Double
u <| v = sum (zipWith (*) u v)

(|>) :: Matrix -> Vector -> Vector
m |> v = map (<| v) m

(><) :: Matrix -> Matrix -> Matrix
m >< n = [ concat [ map (a *) row | a <- mrow ] | mrow <- m, row <- n ]

add, sub :: Matrix -> Matrix -> Matrix
add = zipWith (zipWith (+))
sub = zipWith (zipWith (-))

scale :: Double -> Matrix -> Matrix
scale c = map (map (c *))

normalize :: Vector -> Vector
normalize v = map (/ sqrt (v <| v)) v







identity, pauliZ, pauliX :: Matrix
identity = [[1, 0], [0, 1]]
pauliZ   = [[1, 0], [0, -1]]
pauliX   = [[0, 1], [1, 0]]

observableA :: ASetting -> Matrix
observableA A0 = pauliZ
observableA A1 = pauliX

observableB :: BSetting -> Matrix
observableB B0 = scale (1 / sqrt 2) (add pauliZ pauliX)
observableB B1 = scale (1 / sqrt 2) (sub pauliZ pauliX)



projector :: Matrix -> Outcome -> Matrix
projector o Plus  = scale (1 / 2) (add identity o)
projector o Minus = scale (1 / 2) (sub identity o)



measA :: ASetting -> Outcome -> Matrix
measA a x = projector (observableA a) x >< identity

measB :: BSetting -> Outcome -> Matrix
measB b y = identity >< projector (observableB b) y



probability :: Matrix -> Vector -> Double
probability p psi = psi <| p |> psi

collapse :: Matrix -> Vector -> Vector
collapse p psi = normalize (p |> psi)


coin :: Double -> IO Outcome
coin p = do
  u <- randomRIO (0, 1)
  pure (if u < p then Plus else Minus)




type Source = Vector


maximallyEntangled :: Source
maximallyEntangled = normalize [1, 0, 0, 1]



entangled :: Double -> Source
entangled theta = [cos theta, 0, 0, sin theta]



correlation :: Source -> ASetting -> BSetting -> Double
correlation psi a b = psi <| observableA a >< observableB b |> psi





newtype Quantum a = Quantum { unQuantum :: StateT Vector IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadState Vector)

instance TrialModel Quantum where


  localA a = do
    psi <- get
    liftIO (coin (probability (measA a Plus) psi))
  localB b = do
    psi <- get
    liftIO (coin (probability (measB b Plus) psi))


  jointAB a b = liftA2 (,) (nonlocalA a) (nonlocalB b)





nonlocalA :: ASetting -> Quantum Outcome
nonlocalA a = do
  x <- localA a
  modify (collapse (measA a x))
  pure x

nonlocalB :: BSetting -> Quantum Outcome
nonlocalB b = do
  y <- localB b
  modify (collapse (measB b y))
  pure y





runTrialSource :: Source -> RunTrial IO Quantum
runTrialSource psi (Quantum m) = ReaderT (\_ -> evalStateT m psi)

runTrialQuantum :: RunTrial IO Quantum
runTrialQuantum = runTrialSource maximallyEntangled





testQuantum_fixed :: IO Double
testQuantum_fixed = chsh 200000 fixedSchedule runTrialQuantum


testQuantum_random :: IO Double
testQuantum_random = chsh 200000 randomScheduleIO runTrialQuantum





reportQuantum_fixed :: IO Report
reportQuantum_fixed = seeded 5 (chshReport 80000 fixedSchedule runTrialQuantum)


reportQuantum_random :: IO Report
reportQuantum_random = seeded 6 (chshReport 80000 randomScheduleIO runTrialQuantum)





reportQuantum_partial :: IO Report
reportQuantum_partial = seeded 14 (chshReport 80000 fixedSchedule (runTrialSource (entangled (pi / 8))))



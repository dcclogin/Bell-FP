module CHSH.Experiment where

import CHSH.Util

import Control.Applicative (liftA2)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT(..), ask, runReaderT)
import System.Random (mkStdGen, randomRIO, setStdGen)







class Monad t => TrialModel t where

  localA :: ASetting -> t Outcome

  localB :: BSetting -> t Outcome

  jointAB :: ASetting -> BSetting -> t (Outcome, Outcome)
  jointAB a b = liftA2 (,) (localA a) (localB b)








type Exp e = ReaderT Int e
type RunTrial e t = forall a. t a -> Exp e a


type Context = (ASetting, BSetting)
type Scheduler e = Exp e Context






fixedSchedule :: Monad e => Scheduler e
fixedSchedule = do
  i <- ask
  pure $ case i `mod` 4 of
    0 -> (A0,B0)
    1 -> (A0,B1)
    2 -> (A1,B0)
    _ -> (A1,B1)

randomScheduleIO :: Scheduler IO
randomScheduleIO = do
  ra <- liftIO $ randomRIO (0 :: Int, 1)
  rb <- liftIO $ randomRIO (0 :: Int, 1)
  pure (if ra == 0 then A0 else A1, if rb == 0 then B0 else B1)



seeded :: Int -> IO a -> IO a
seeded s act = setStdGen (mkStdGen s) >> act













data Record = Record ASetting BSetting Outcome Outcome
  deriving Eq

trial :: (Monad e, TrialModel t)
      => Scheduler e -> (Context -> RunTrial e t) -> Exp e Record
trial sched membrane = do
  s@(a, b) <- sched
  (x, y)   <- membrane s (jointAB a b)
  pure (Record a b x y)


blind :: RunTrial e t -> Context -> RunTrial e t
blind runTrial _ = runTrial



experiment :: Monad e => Int -> Exp e Record -> e [Record]
experiment n oneTrial = mapM (runReaderT oneTrial) [0 .. n - 1]










every :: (Bounded a, Enum a) => [a]
every = [minBound .. maxBound]



contexts :: [Context]
contexts = liftA2 (,) every every

outcomePairs :: [(Outcome, Outcome)]
outcomePairs = liftA2 (,) every every

pages :: [Record]
pages = Record <$> every <*> every <*> every <*> every



newtype Empirical = Empirical [(Record, Int)]
  deriving Eq

empirical :: [Record] -> Empirical
empirical rs = Empirical [ (p, length (filter (== p) rs)) | p <- pages ]

type Event = (Outcome, Outcome) -> Bool


numTrials :: Empirical -> ASetting -> BSetting -> Event -> Int
numTrials (Empirical m) a b p =
  sum [ k | (Record a' b' x y, k) <- m, (a', b') == (a, b), p (x, y) ]



freq :: Empirical -> ASetting -> BSetting -> Event -> Double
freq m a b p =
  fromIntegral (numTrials m a b p) / fromIntegral (numTrials m a b (const True))









correlator :: Empirical -> ASetting -> BSetting -> Double
correlator m a b =
  sum [ fromIntegral (trialValue xy) * freq m a b (== xy) | xy <- outcomePairs ]


chsh :: (Monad e, TrialModel t)
     => Int -> Scheduler e -> RunTrial e t -> e Double
chsh n sched runTrial =
  chshOf . correlator . empirical <$> experiment n (trial sched (blind runTrial))

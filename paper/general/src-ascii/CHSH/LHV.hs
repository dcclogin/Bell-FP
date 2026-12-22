module CHSH.LHV where

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling

import Control.Monad.Reader
import Control.Monad.Identity
import System.Random (randomRIO)








data Lambda = Lambda
  { a0 :: Outcome
  , a1 :: Outcome
  , b0 :: Outcome
  , b1 :: Outcome
  } deriving Eq

newtype LHV a = LHV { unLHV :: Reader Lambda a }
  deriving newtype (Functor, Applicative, Monad, MonadReader Lambda)

instance TrialModel LHV where
  localA A0 = asks a0
  localA A1 = asks a1
  localB B0 = asks b0
  localB B1 = asks b1



lambdaAllPlus :: Lambda
lambdaAllPlus = Lambda Plus Plus Plus Plus


lambdaAntiAll :: Lambda
lambdaAntiAll = Lambda Plus Plus Minus Minus


allLambdas :: [Lambda]
allLambdas =
  [ Lambda x0 x1 y0 y1
  | x0 <- allOutcomes
  , x1 <- allOutcomes
  , y0 <- allOutcomes
  , y1 <- allOutcomes
  ]
  where allOutcomes = [Minus, Plus]










type Sampler e = Exp e Lambda

plus2, uniformAll :: Applicative e => Sampler e
plus2      = pure lambdaAllPlus
uniformAll = ReaderT (uniformCycle allLambdas)


minus2, altExtrema :: Applicative e => Sampler e
minus2     = pure lambdaAntiAll
altExtrema =
  ReaderT (\i -> if even i then pure lambdaAllPlus else pure lambdaAntiAll)









biasPlus2Loophole, biasPlus2Blocks :: Applicative e =>
  Int -> Int -> Sampler e
biasPlus2Loophole = \k m -> ReaderT $
  \i -> if (i `mod` m) < k then pure lambdaAllPlus else pure lambdaAntiAll
biasPlus2Blocks = \k m -> ReaderT $
  \i -> let blk = i `div` 4
        in pure $ if (blk `mod` m) < k then lambdaAllPlus else lambdaAntiAll





uniformBlocks :: Applicative e => Sampler e
uniformBlocks = ReaderT (\i -> uniformCycle allLambdas (i `div` 4))



biasedPlus2IO :: Double -> Sampler IO
biasedPlus2IO p = do
  u <- liftIO (randomRIO (0.0, 1.0))
  pure $ if u < p then lambdaAllPlus else lambdaAntiAll




fresh :: e Lambda -> Sampler e
fresh draw = ReaderT (const draw)



uniformIO :: IO Lambda
uniformIO = (allLambdas !!) <$> randomRIO (0, length allLambdas - 1)






runTrialLHV :: Functor e => Sampler e -> RunTrial e LHV
runTrialLHV samp (LHV r) = runReader r <$> samp




lhvCHSHId :: Int -> Sampler Identity -> Scheduler Identity -> Double
lhvCHSHId n samp sched =
  runIdentity (chsh n sched (runTrialLHV samp))

lhvCHSHIO :: Int -> Sampler IO -> Scheduler IO -> IO Double
lhvCHSHIO n samp sched =
  chsh n sched (runTrialLHV samp)

testLHV_uniform_fixed :: Double
testLHV_uniform_fixed = lhvCHSHId 20000 uniformAll fixedSchedule


testLHV_uniform_random :: IO Double
testLHV_uniform_random = lhvCHSHIO 200000 uniformAll randomScheduleIO


testLHV_plus2 :: Double
testLHV_plus2 = lhvCHSHId 20000 plus2 fixedSchedule


testLHV_minus2 :: Double
testLHV_minus2 = lhvCHSHId 20000 minus2 fixedSchedule



testLHV_bias_loophole_7of8 :: Double
testLHV_bias_loophole_7of8 =
  lhvCHSHId 20000 (biasPlus2Loophole 7 8) fixedSchedule


testLHV_bias_blocks_7of8 :: Double
testLHV_bias_blocks_7of8 =
  lhvCHSHId 20000 (biasPlus2Blocks 7 8) fixedSchedule


testLHV_biasIO :: Double -> IO Double
testLHV_biasIO p = lhvCHSHIO 200000 (biasedPlus2IO p) fixedSchedule





reportLHV_uniform_fixed :: Report
reportLHV_uniform_fixed =
  runIdentity (chshReport 80000 fixedSchedule (runTrialLHV uniformAll))






reportLHV_uniform_random :: IO Report
reportLHV_uniform_random =
  seeded 1 (chshReport 80000 randomScheduleIO (runTrialLHV uniformAll))



reportLHV_bias_loophole_7of8 :: Report
reportLHV_bias_loophole_7of8 =
  runIdentity (chshReport 80000 fixedSchedule (runTrialLHV (biasPlus2Loophole 7 8)))


reportLHV_bias_blocks_7of8 :: Report
reportLHV_bias_blocks_7of8 =
  runIdentity (chshReport 80000 fixedSchedule (runTrialLHV (biasPlus2Blocks 7 8)))


module Main (main) where

-- The exact tables of the scenarios that the interactive page offers,
-- from the Haskell package itself, as JSON on standard output:
--
--   cabal run -v0 bell-fp-interactive-dump > ../expected.json
--
-- For each scenario: the key the page uses, the 16 counts of the table
-- of one run (contexts (A0,B0) (A0,B1) (A1,B0) (A1,B1), outcome pairs
-- ++ +- -+ -- in each), the CHSH value, the conditions the run violates
-- and, where there is one, the eight frequencies of the separate check.
-- The first 31 scenarios are the runs of the paper, with its seeds
-- (paper/general/gen/PaperData.hs); the others are combinations the page
-- allows beyond them, among them the trials with Bob's box first.

import CHSH.Util
import CHSH.Experiment
import CHSH.NoSignaling
import CHSH.BellTable (runTrialBellHiddenState)
import CHSH.Clocked (runTrialClockLoose, runTrialClockTight)
import CHSH.Identity (liftIdentity)
import CHSH.LHV
import CHSH.PR (prConstraint, runTrialPR, suchThat)
import CHSH.PRState (runTrialPRHiddenState)
import CHSH.Quantum
import CHSH.Shared (runTrialState)
import CHSH.Superdet
import Separate

import Data.Functor.Identity (Identity, runIdentity)
import Data.List (intercalate)

n, nSep :: Int
n = 80000
nSep = 20000

data Scenario = Scenario
  { key :: String
  , run :: IO Report
  , sep :: Maybe (IO [Double])
  }

fixedId :: TrialModel t => RunTrial Identity t -> IO Report
fixedId m = pure (runIdentity (chshReport n fixedSchedule m))

randomIO :: TrialModel t => Int -> RunTrial IO t -> IO Report
randomIO s m = seeded s (chshReport n randomScheduleIO m)

fixedIO :: TrialModel t => Int -> RunTrial IO t -> IO Report
fixedIO s m = seeded s (chshReport n fixedSchedule m)

-- the eight frequencies of noSignalingReport, in its order
separate :: (Monad e, TrialModel t) => RunTrial e t -> e [Double]
separate m = do
  (_, (a00, a01)) <- checkNoSignalA nSep 0.02 m A0
  (_, (a10, a11)) <- checkNoSignalA nSep 0.02 m A1
  (_, (b00, b10)) <- checkNoSignalB nSep 0.02 m B0
  (_, (b01, b11)) <- checkNoSignalB nSep 0.02 m B1
  pure [a00, a01, a10, a11, b00, b10, b01, b11]

sepId :: TrialModel t => RunTrial Identity t -> Maybe (IO [Double])
sepId m = Just (pure (runIdentity (separate m)))

sepIO :: TrialModel t => Int -> RunTrial IO t -> Maybe (IO [Double])
sepIO s m = Just (seeded s (separate m))

-- A trial with Bob's box first (PaperData.hs): for the boxes whose joint
-- response is the default, the two local responses in the other order.
trialBobFirst :: (Monad e, TrialModel t) => Scheduler e -> RunTrial e t -> Exp e Record
trialBobFirst sched runTrial = do
  (a, b) <- sched
  (x, y) <- runTrial (do { y' <- localB b; x' <- localA a; pure (x', y') })
  pure (Record a b x y)

-- The PR box with Bob's coin drawn first (PaperData.hs).
prBobFirst :: Scheduler IO -> Exp IO Record
prBobFirst sched = do
  (a, b) <- sched
  (x, y) <- runTrialPR (do { y' <- localB b; x' <- localA a; pure (x', y') } `suchThat` prConstraint a b)
  pure (Record a b x y)

-- The quantum boxes with Bob's measurement first: the joint response of
-- CHSH.Quantum, with its two computations in the other order.
quantumBobFirst :: Source -> Scheduler IO -> Exp IO Record
quantumBobFirst psi sched = do
  (a, b) <- sched
  (x, y) <- runTrialSource psi (do { y' <- nonlocalB b; x' <- nonlocalA a; pure (x', y') })
  pure (Record a b x y)

bobId :: TrialModel t => RunTrial Identity t -> IO Report
bobId m = pure (runIdentity (report n (trialBobFirst fixedSchedule m)))

scenarios :: [Scenario]
scenarios =
  -- the runs of the paper, with its seeds
  [ Scenario "pure-fixed" (fixedId liftIdentity) (sepId liftIdentity)
  , Scenario "pure-random" (randomIO 0 liftIdentity) (sepId liftIdentity)
  , Scenario "shared" (fixedId runTrialState) (sepId runTrialState)
  , Scenario "clock-visible-fixed" (fixedId runTrialClockLoose) (sepId runTrialClockLoose)
  , Scenario "clock-visible-random" (randomIO 2 runTrialClockLoose) (sepId runTrialClockLoose)
  , Scenario "clock-hidden-fixed" (fixedId runTrialClockTight) (sepId runTrialClockTight)
  , Scenario "clock-hidden-random" (randomIO 3 runTrialClockTight) (sepId runTrialClockTight)
  , Scenario "lhv-plus2" (fixedId (runTrialLHV plus2)) (sepId (runTrialLHV plus2))
  , Scenario "lhv-minus2" (fixedId (runTrialLHV minus2)) (sepId (runTrialLHV minus2))
  , Scenario "lhv-uniform-fixed" (fixedId (runTrialLHV uniformAll)) (sepId (runTrialLHV uniformAll))
  , Scenario "lhv-uniform-random" (randomIO 1 (runTrialLHV uniformAll)) (sepId (runTrialLHV uniformAll))
  , Scenario "lhv-loophole" (fixedId (runTrialLHV (biasPlus2Loophole 7 8)))
      (sepId (runTrialLHV (biasPlus2Loophole 7 8)))
  , Scenario "lhv-blocks" (fixedId (runTrialLHV (biasPlus2Blocks 7 8)))
      (sepId (runTrialLHV (biasPlus2Blocks 7 8)))
  , Scenario "lhv-fresh" (fixedIO 13 (runTrialLHV (fresh uniformIO)))
      (sepIO 113 (runTrialLHV (fresh uniformIO)))
  , Scenario "superdet-cheat-fixed" (pure (runIdentity (reportSuperdet n fixedSchedule cheatLam))) Nothing
  , Scenario "superdet-cheat-random" (seeded 4 (reportSuperdet n randomScheduleIO cheatLam)) Nothing
  , Scenario "superdet-legal" (pure (runIdentity (reportSuperdet n fixedSchedule legalAllPlus))) Nothing
  , Scenario "superdet-cheatns" (seeded 10 (reportSuperdet n randomScheduleIO cheatNS)) Nothing
  , Scenario "peek-fixed" (fixedId (runTrialLHV (peek fixedSchedule cheatLam)))
      (sepId (runTrialLHV (peek fixedSchedule cheatLam)))
  , Scenario "peek-random" (randomIO 4 (runTrialLHV (peek randomScheduleIO cheatLam)))
      (sepIO 120 (runTrialLHV (peek randomScheduleIO cheatLam)))
  , Scenario "quantum-fixed" (fixedIO 5 runTrialQuantum) (sepIO 105 runTrialQuantum)
  , Scenario "quantum-random" (randomIO 6 runTrialQuantum) (sepIO 105 runTrialQuantum)
  , Scenario "quantum-partial" (fixedIO 14 (runTrialSource (entangled (pi / 8))))
      (sepIO 114 (runTrialSource (entangled (pi / 8))))
  , Scenario "pr-fixed" (fixedIO 7 runTrialPR) (sepIO 107 runTrialPR)
  , Scenario "pr-random" (randomIO 8 runTrialPR) (sepIO 107 runTrialPR)
  , Scenario "prstate-uniform-fixed" (fixedId (runTrialPRHiddenState uniformAll))
      (sepId (runTrialPRHiddenState uniformAll))
  , Scenario "prstate-uniform-random" (randomIO 11 (runTrialPRHiddenState uniformAll))
      (sepId (runTrialPRHiddenState uniformAll))
  , Scenario "prstate-plus2" (fixedId (runTrialPRHiddenState plus2)) (sepId (runTrialPRHiddenState plus2))
  , Scenario "bell-blocks-fixed" (fixedId (runTrialBellHiddenState uniformBlocks))
      (sepId (runTrialBellHiddenState uniformBlocks))
  , Scenario "bell-uniform-random" (randomIO 15 (runTrialBellHiddenState uniformAll))
      (sepId (runTrialBellHiddenState uniformAll))
  , Scenario "bell-uniform-fixed" (fixedId (runTrialBellHiddenState uniformAll))
      (sepId (runTrialBellHiddenState uniformAll))

  -- more of what the page allows
  , Scenario "x-lhv-alt-fixed" (fixedId (runTrialLHV altExtrema)) (sepId (runTrialLHV altExtrema))
  , Scenario "x-lhv-blocks16-random" (randomIO 21 (runTrialLHV uniformBlocks))
      (sepId (runTrialLHV uniformBlocks))
  , Scenario "x-lhv-biased-fixed" (fixedIO 22 (runTrialLHV (biasedPlus2IO 0.75)))
      (sepIO 122 (runTrialLHV (biasedPlus2IO 0.75)))
  , Scenario "x-lhv-loophole-random" (randomIO 23 (runTrialLHV (biasPlus2Loophole 7 8)))
      (sepId (runTrialLHV (biasPlus2Loophole 7 8)))
  , Scenario "x-prstate-fresh-random" (randomIO 24 (runTrialPRHiddenState (fresh uniformIO)))
      (sepIO 124 (runTrialPRHiddenState (fresh uniformIO)))
  , Scenario "x-prstate-peek-fixed" (fixedId (runTrialPRHiddenState (peek fixedSchedule cheatLam)))
      (sepId (runTrialPRHiddenState (peek fixedSchedule cheatLam)))
  , Scenario "x-bell-fresh-fixed" (fixedIO 25 (runTrialBellHiddenState (fresh uniformIO)))
      (sepIO 125 (runTrialBellHiddenState (fresh uniformIO)))
  , Scenario "x-bell-minus2-fixed" (fixedId (runTrialBellHiddenState minus2))
      (sepId (runTrialBellHiddenState minus2))
  , Scenario "x-superdet-cheatns-fixed" (seeded 26 (reportSuperdet n fixedSchedule cheatNS)) Nothing
  , Scenario "x-quantum-0-fixed" (fixedIO 27 (runTrialSource (entangled 0)))
      (sepIO 127 (runTrialSource (entangled 0)))
  , Scenario "x-quantum-pi16-random" (randomIO 28 (runTrialSource (entangled (pi / 16))))
      (sepIO 128 (runTrialSource (entangled (pi / 16))))
  , Scenario "x-quantum-3pi16-fixed" (fixedIO 29 (runTrialSource (entangled (3 * pi / 16))))
      (sepIO 129 (runTrialSource (entangled (3 * pi / 16))))

  -- Bob's box first
  , Scenario "x-shared-bob" (bobId runTrialState) Nothing
  , Scenario "x-quantum-bob-fixed" (seeded 5 (report n (quantumBobFirst maximallyEntangled fixedSchedule))) Nothing
  , Scenario "x-quantum-pi8-bob-random"
      (seeded 30 (report n (quantumBobFirst (entangled (pi / 8)) randomScheduleIO))) Nothing
  , Scenario "x-pr-bob-fixed" (seeded 7 (report n (prBobFirst fixedSchedule))) Nothing
  , Scenario "x-pr-bob-random" (seeded 8 (report n (prBobFirst randomScheduleIO))) Nothing
  , Scenario "x-prstate-bob-fixed" (bobId (runTrialPRHiddenState uniformAll)) Nothing
  , Scenario "x-prstate-bob-random"
      (seeded 11 (report n (trialBobFirst randomScheduleIO (runTrialPRHiddenState uniformAll)))) Nothing
  , Scenario "x-bell-bob-fixed" (bobId (runTrialBellHiddenState uniformAll)) Nothing
  , Scenario "x-bell-bob-blocks" (bobId (runTrialBellHiddenState uniformBlocks)) Nothing
  , Scenario "x-bell-bob-random"
      (seeded 15 (report n (trialBobFirst randomScheduleIO (runTrialBellHiddenState uniformAll)))) Nothing
  ]

countsOf :: Report -> [Int]
countsOf r = [ numTrials (table r) a b (== xy) | (a, b) <- contexts, xy <- outcomePairs ]

json :: Scenario -> IO String
json s = do
  r <- run s
  fs <- sequence (sep s)
  pure $ "{\"key\":" ++ show (key s)
      ++ ",\"counts\":[" ++ intercalate "," (map show (countsOf r)) ++ "]"
      ++ ",\"chsh\":" ++ show (chshValue r)
      ++ ",\"signaling\":[" ++ intercalate "," (map show (signaling r)) ++ "]"
      ++ ",\"sep\":" ++ maybe "null" (\ps -> "[" ++ intercalate "," (map show ps) ++ "]") fs
      ++ "}"

main :: IO ()
main = do
  rows <- mapM json scenarios
  putStrLn ("[\n" ++ intercalate ",\n" rows ++ "\n]")

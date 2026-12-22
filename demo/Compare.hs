module Main (main) where

-- This package's sampler and trial code against the earlier code in
-- demo/Old.hs, run for run, and the runs that show what the shared
-- step lets a sampler do:
--
--   cabal run bell-fp-compare
--
-- Every model of the paper is run twice, through the earlier sampler
-- code (demo/Old.hs) and through this package's, from the same seed.
-- The program stops if any two tables differ. What is compared is the
-- code that draws strategies and runs trials: both sides use this
-- package's trial models. (The quantum and PR models themselves have
-- changed since then, see CHSH.Quantum and CHSH.PR, so their tables
-- are not the earlier ones.)

import CHSH.Experiment
import CHSH.NoSignaling
import CHSH.Clocked (runTrialClockLoose, runTrialClockTight)
import CHSH.Identity (liftIdentity)
import CHSH.LHV
import CHSH.PR (runTrialPR)
import CHSH.PRState (runTrialPRHiddenState)
import CHSH.Quantum (runTrialQuantum)
import CHSH.Shared (runTrialState)
import CHSH.Superdet
import Old

import Control.Monad (forM, forM_, unless)
import Data.Functor.Identity (Identity, runIdentity)
import Data.List (intercalate)
import System.Exit (exitFailure)
import Text.Printf (printf)

n :: Int
n = 80000

data Row = Row
  { model    :: String
  , sampler  :: String       -- empty for none
  , schedule :: String
  , oldRun   :: IO Report    -- the earlier code
  , newRun   :: IO Report    -- this package's
  }

exact :: Report -> IO Report
exact = pure

fixedOld, fixedNew :: TrialModel t => RunTrial Identity t -> IO Report
fixedOld m = exact (runIdentity (report n (oldTrial fixedSchedule m)))
fixedNew m = exact (runIdentity (chshReport n fixedSchedule m))

randomOld, randomNew :: TrialModel t => Int -> RunTrial IO t -> IO Report
randomOld s m = seeded s (report n (oldTrial randomScheduleIO m))
randomNew s m = seeded s (chshReport n randomScheduleIO m)

-- every model of the paper, as app/Main.hs runs it
models :: [Row]
models =
  [ Row "Pure boxes" "" "fixed" (fixedOld liftIdentity) (fixedNew liftIdentity)
  , Row "Pure boxes" "" "random" (randomOld 0 liftIdentity) (randomNew 0 liftIdentity)
  , Row "Local hidden variables" "plus2" "fixed"
      (fixedOld (oldRunTrialLHV oldPlus2)) (fixedNew (runTrialLHV plus2))
  , Row "Local hidden variables" "minus2" "fixed"
      (fixedOld (oldRunTrialLHV oldMinus2)) (fixedNew (runTrialLHV minus2))
  , Row "Local hidden variables" "uniformAll" "fixed"
      (fixedOld (oldRunTrialLHV oldUniformAll)) (fixedNew (runTrialLHV uniformAll))
  , Row "Local hidden variables" "uniformAll" "random"
      (randomOld 1 (oldRunTrialLHV oldUniformAll)) (randomNew 1 (runTrialLHV uniformAll))
  , Row "Local hidden variables" "biasPlus2Loophole 7 8" "fixed"
      (fixedOld (oldRunTrialLHV (oldBiasPlus2Loophole 7 8)))
      (fixedNew (runTrialLHV (biasPlus2Loophole 7 8)))
  , Row "Local hidden variables" "biasPlus2Blocks 7 8" "fixed"
      (fixedOld (oldRunTrialLHV (oldBiasPlus2Blocks 7 8)))
      (fixedNew (runTrialLHV (biasPlus2Blocks 7 8)))
  , Row "Clocked boxes, clock visible" "" "fixed"
      (fixedOld runTrialClockLoose) (fixedNew runTrialClockLoose)
  , Row "Clocked boxes, clock visible" "" "random"
      (randomOld 2 runTrialClockLoose) (randomNew 2 runTrialClockLoose)
  , Row "Clocked boxes, clock hidden" "" "fixed"
      (fixedOld runTrialClockTight) (fixedNew runTrialClockTight)
  , Row "Clocked boxes, clock hidden" "" "random"
      (randomOld 3 runTrialClockTight) (randomNew 3 runTrialClockTight)
  , Row "Superdeterminism" "cheatLam" "fixed"
      (exact (runIdentity (report n (oldTrialSuperdet fixedSchedule oldCheatLam))))
      (exact (runIdentity (reportSuperdet n fixedSchedule cheatLam)))
  , Row "Superdeterminism" "cheatLam" "random"
      (seeded 4 (report n (oldTrialSuperdet randomScheduleIO oldCheatLam)))
      (seeded 4 (reportSuperdet n randomScheduleIO cheatLam))
  , Row "Superdeterminism" "legalAllPlus" "fixed"
      (exact (runIdentity (report n (oldTrialSuperdet fixedSchedule oldLegalAllPlus))))
      (exact (runIdentity (reportSuperdet n fixedSchedule legalAllPlus)))
  , Row "Superdeterminism" "cheatNS" "random"
      (seeded 10 (report n (oldTrialSuperdet randomScheduleIO oldCheatNS)))
      (seeded 10 (reportSuperdet n randomScheduleIO cheatNS))
  , Row "Shared state" "" "fixed" (fixedOld runTrialState) (fixedNew runTrialState)
  , Row "Quantum" "" "fixed"
      (seeded 5 (report n (oldTrial fixedSchedule runTrialQuantum)))
      (seeded 5 (chshReport n fixedSchedule runTrialQuantum))
  , Row "Quantum" "" "random" (randomOld 6 runTrialQuantum) (randomNew 6 runTrialQuantum)
  , Row "PR box" "" "fixed"
      (seeded 7 (report n (oldTrial fixedSchedule runTrialPR)))
      (seeded 7 (chshReport n fixedSchedule runTrialPR))
  , Row "PR box" "" "random" (randomOld 8 runTrialPR) (randomNew 8 runTrialPR)
  , Row "PR hidden state" "uniformAll" "fixed"
      (fixedOld (oldRunTrialPRHiddenState oldUniformAll))
      (fixedNew (runTrialPRHiddenState uniformAll))
  , Row "PR hidden state" "uniformAll" "random"
      (randomOld 11 (oldRunTrialPRHiddenState oldUniformAll))
      (randomNew 11 (runTrialPRHiddenState uniformAll))
  , Row "PR hidden state" "plus2" "fixed"
      (fixedOld (oldRunTrialPRHiddenState oldPlus2))
      (fixedNew (runTrialPRHiddenState plus2))
  ]

-- The runs about the shared step. Each sampler has the legal type
-- Sampler e. For the two peek rows, the "old" run is v1.0's
-- superdeterministic membrane, oldRunTrialSuperdet sched oldCheatLam,
-- which must give the same table.
stepRows :: [Row]
stepRows =
  [ Row "" "uniformAll" "fixed"
      (fixedOld (oldRunTrialLHV oldUniformAll)) (fixedNew (runTrialLHV uniformAll))
  , Row "" "biasPlus2Loophole 7 8" "fixed"
      (fixedOld (oldRunTrialLHV (oldBiasPlus2Loophole 7 8)))
      (fixedNew (runTrialLHV (biasPlus2Loophole 7 8)))
  , Row "" "peek fixedSchedule cheatLam" "fixed"
      (fixedNew (oldRunTrialSuperdet fixedSchedule oldCheatLam))
      (fixedNew (runTrialLHV (peek fixedSchedule cheatLam)))
  , Row "" "peek randomScheduleIO cheatLam" "random"
      (randomNew 4 (oldRunTrialSuperdet randomScheduleIO oldCheatLam))
      (randomNew 4 (runTrialLHV (peek randomScheduleIO cheatLam)))
  , Row "" "uniformAll" "random"
      (randomOld 1 (oldRunTrialLHV oldUniformAll)) (randomNew 1 (runTrialLHV uniformAll))
  , Row "" "fresh uniformIO" "fixed"
      (seeded 13 (chshReport n fixedSchedule (runTrialLHV (fresh uniformIO))))
      (seeded 13 (chshReport n fixedSchedule (runTrialLHV (fresh uniformIO))))
  ]

------------------------------------------------------------

verdict :: Report -> String
verdict r
  | noSignalingIn r = "ok"
  | otherwise       = "violated: " ++ intercalate ", " (signaling r)

sameTable :: Report -> Report -> Bool
sameTable r r' = table r == table r' && signaling r == signaling r'

runRows :: String -> [Row] -> IO [(Row, Report)]
runRows what rows = forM rows $ \r -> do
  old <- oldRun r
  new <- newRun r
  unless (sameTable old new) $ do
    putStrLn (what ++ ": the two versions differ on "
              ++ intercalate ", " [model r, sampler r, schedule r])
    exitFailure
  pure (r, new)

main :: IO ()
main = do
  ms <- runRows "every model" models
  ss <- runRows "the shared step" stepRows

  printf "Every model of the paper, %d trials per run: this package's trial and sampler code gives the same table as the earlier code\n" n
  putStrLn (replicate 92 '-')
  forM_ ms $ \(r, rep) ->
    printf "%-29s %-30s %-7s %7.3f   %s\n"
      (model r) (sampler r) (schedule r) (chshValue rep) (verdict rep)
  putStrLn ""
  putStrLn "Samplers of the legal type, and the step they share with the schedule"
  putStrLn (replicate 92 '-')
  forM_ ss $ \(r, rep) ->
    printf "%-38s %-7s %7.3f   %s\n"
      (sampler r) (schedule r) (chshValue rep) (verdict rep)

module CHSH.Util where

import System.Random (randomRIO)

------------------------------------------------------------
-- Outcomes and settings

-- We have an experiment with the following ingredients:
--   - two black boxes, one with Alice and one with Bob
--   - each black box has one input with two possible values
--   - each black box produces +/-1 as output
--   - the internals of the black boxes are unknown but are
--     subject to possible constraints we will explore

-- Each party has two possible settings (inputs to their black box)

data ASetting = A0 | A1 deriving (Eq, Enum, Bounded)
data BSetting = B0 | B1 deriving (Eq, Enum, Bounded)

-- A CHSH trial with settings (a,b) produces a pair (x,y).
-- The score is +/-1 indicating agreement or disagreement

data Outcome = Plus | Minus deriving (Eq, Enum, Bounded)

-- Sample an unbiased sign (±1) as Outcome
randomOutcome :: IO Outcome
randomOutcome = do
  r <- randomRIO (0 :: Int, 1)
  pure $ if r == 0 then Minus else Plus

flipOutcome :: Outcome -> Outcome
flipOutcome Minus = Plus
flipOutcome Plus  = Minus

trialValue :: (Outcome, Outcome) -> Int
trialValue (x, y) | x == y    = 1
                  | otherwise = -1

-- The CHSH expression of a number given per context: the score of a
-- single trial, or the correlator of a table (CHSH.Experiment)
chshOf :: Num r => (ASetting -> BSetting -> r) -> r
chshOf v = v A0 B0 + v A0 B1 + v A1 B0 - v A1 B1

-- Sampling

uniformCycle :: Applicative e => [a] -> Int -> e a
uniformCycle xs i = pure (xs !! (i `mod` length xs))

------------------------------------------------------------

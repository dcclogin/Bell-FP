module CHSH.Util where

import System.Random (randomRIO)













data ASetting = A0 | A1 deriving (Eq, Enum, Bounded)
data BSetting = B0 | B1 deriving (Eq, Enum, Bounded)




data Outcome = Plus | Minus deriving (Eq, Enum, Bounded)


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



chshOf :: Num r => (ASetting -> BSetting -> r) -> r
chshOf v = v A0 B0 + v A0 B1 + v A1 B0 - v A1 B1



uniformCycle :: Applicative e => [a] -> Int -> e a
uniformCycle xs i = pure (xs !! (i `mod` length xs))



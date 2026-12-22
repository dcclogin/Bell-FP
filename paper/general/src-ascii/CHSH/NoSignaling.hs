module CHSH.NoSignaling where

import CHSH.Util
import CHSH.Experiment

import Data.List (intercalate)
import Text.Printf (printf)

















data Comparison = Comparison
  { condition :: String
  , first     :: (Int, Int)
  , second    :: (Int, Int)
  }

comparisons :: Empirical -> [Comparison]
comparisons m = [ alice a | a <- [A0, A1] ] ++ [ bob b | b <- [B0, B1] ]
  where
    alice a   = Comparison ("Alice at " ++ showA a) (plusA a B0) (plusA a B1)
    bob b     = Comparison ("Bob at " ++ showB b) (plusB A0 b) (plusB A1 b)
    plusA a b = (numTrials m a b (\(x, _) -> x == Plus), numTrials m a b anything)
    plusB a b = (numTrials m a b (\(_, y) -> y == Plus), numTrials m a b anything)
    anything  = const True











violated :: Comparison -> Bool
violated (Comparison _ (k1, n1) (k2, n2)) =
  n1 == 0 || n2 == 0 || abs (p1 - p2) > 4 * se
  where
    p1 = fromIntegral k1 / fromIntegral n1 :: Double
    p2 = fromIntegral k2 / fromIntegral n2
    p  = fromIntegral (k1 + k2) / fromIntegral (n1 + n2)
    se = sqrt (p * (1 - p) * (1 / fromIntegral n1 + 1 / fromIntegral n2))




data Report = Report
  { table     :: Empirical
  , chshValue :: Double
  , signaling :: [String]
  }

report :: Monad e => Int -> Exp e Record -> e Report
report n oneTrial = do
  m <- empirical <$> experiment n oneTrial
  pure (Report m (chshOf (correlator m))
                 [ condition c | c <- comparisons m, violated c ])


chshReport :: (Monad e, TrialModel t)
           => Int -> Scheduler e -> RunTrial e t -> e Report
chshReport n sched runTrial = report n (trial sched (blind runTrial))

noSignalingIn :: Report -> Bool
noSignalingIn = null . signaling




showA :: ASetting -> String
showA A0 = "A0"
showA A1 = "A1"

showB :: BSetting -> String
showB B0 = "B0"
showB B1 = "B1"



renderTable :: Empirical -> String
renderTable m = unlines $
    "a   b   |  ++     +-     -+     --    | P(x=+) P(y=+)  trials"
  : [ showA a ++ "  " ++ showB b ++ "  | "
      ++ concat [ cell (freq m a b (== xy)) | xy <- outcomePairs ]
      ++ "| " ++ cell (freq m a b (\(x, _) -> x == Plus))
      ++ cell (freq m a b (\(_, y) -> y == Plus))
      ++ show (numTrials m a b (const True))
    | (a, b) <- contexts ]
  where
    cell :: Double -> String
    cell v = printf "%-7.3f" v



renderComparisons :: Empirical -> String
renderComparisons m = unlines
  [ printf "%-12s %s  vs  %s   %s" (condition c)
      (prob (first c)) (prob (second c)) (verdict c)
  | c <- comparisons m ]
  where
    prob :: (Int, Int) -> String
    prob (_, 0) = "  n/a"
    prob (k, k') = printf "%.3f" (fromIntegral k / fromIntegral k' :: Double)
    verdict c = if violated c then "violated" else "ok"

renderReport :: Report -> String
renderReport r = concat
  [ renderTable (table r)
  , "CHSH = " ++ show (chshValue r) ++ "\n"
  , renderComparisons (table r)
  , if noSignalingIn r
      then "OK No-signaling holds in this run\n"
      else "FAILED No-signaling VIOLATED in this run: "
           ++ intercalate ", " (signaling r) ++ "\n" ]

printReport :: Report -> IO ()
printReport = putStr . renderReport



-- | Tests: the examples compute what they should, both conversions commute
-- with stepping, and the Cantor-square map agrees with the shift computer.
module Main (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import System.IO (BufferMode (..), hSetBuffering, stdout)

import Conversion
import Examples
import qualified ShiftDynamics as SC
import ShiftDynamics (SC)
import Tape
import TuringMachines
import VisDynamics

-- | Each check has a name and passes or fails.
checks :: [(String, Bool)]
checks =
  [ ("flipper inverts",          tmOutput flipper "0110" == "1001")
  , ("incrementer 1011 -> 1100", tmOutput incrementer "1011" == "1100")
  , ("incrementer 111 -> 1000",  tmOutput incrementer "111" == "1000")
  , ("busy beaver: 6 ones",      tmOutput busyBeaver3 "" == "111111")
  , ("busy beaver: 14 steps",    length (run busyBeaver3 (initConfig busyBeaver3 "")) == 15)
  , ("AND gate",                 gate (&&) "1011" "1101" == "1001")
  , ("XOR gate",                 gate (/=) "1011" "0110" == "1101")
  ]
  ++ [ ("TM -> SC commutes: " ++ n, tmToSCCommutes tm i 60) | (n, tm, i) <- tms ]
  ++ [ ("SC -> TM commutes: moore",  scToTMCommutes '0' mooreExample (fromList '0' "0110110") 30)
     , ("SC -> TM commutes: AND",    scToTMCommutes '0' (gateSC (&&)) (gateTape "1011" "1101") 12) ]
  ++ [ ("SC -> TM -> SC round trip: " ++ n, roundTrip tm i 40) | (n, tm, i) <- tms ]
  ++ [ ("square map agrees: moore",
          squareMapAgrees "01" (allLetters "01") mooreExample (Tape '0' "1101" "0110110") 30)
     , ("square map agrees: AND",
          squareMapAgrees "01" (allLetters "01") (gateSC (&&)) (gateTape "1011" "1101") 12)
     , ("square map agrees: incrementer",
          squareMapAgrees (tmAlphabet [0 .. 2] "01_") (tmLetters [0 .. 2] "01_") (tmToSC incrementer)
                          (configToSeq (initConfig incrementer "1011")) 12)
     , ("square map agrees: minsky",
          squareMapAgrees (tmAlphabet [1 .. 7] "01yA") (tmLetters [1 .. 7] "01yA") universalSC
                          (configToSeq (initConfig minskyUTM "1y0A1")) 40)
     , ("square map agrees: zigzag",
          squareMapAgrees (tmAlphabet [0, 1] "01") (tmLetters [0, 1] "01") (tmToSC zigzag)
                          (configToSeq (initConfig zigzag "0110")) 40)
       -- A reversible machine gives an injective map on valid configurations,
       -- but not on all sequences over Q ∪ Σ.
     , ("square map injective: zigzag",
          null (overlaps (blocks (tmAlphabet [0, 1] "01") (tmLetters [0, 1] "01") (tmToSC zigzag))))
     , ("square map not injective on all sequences: zigzag",
          not (null (overlaps (blocks (tmAlphabet [0, 1] "01") (allLetters (tmAlphabet [0, 1] "01")) (tmToSC zigzag)))))
     , ("square map not injective: flipper (it halts)",
          not (null (overlaps (blocks (tmAlphabet [0] "01_") (tmLetters [0] "01_") (tmToSC flipper))))) ]
  where
    tms = [ ("flipper", flipper, "0110"), ("incrementer", incrementer, "1011")
          , ("busy beaver", busyBeaver3, ""), ("minsky", minskyUTM, "1y0A1")
          , ("zigzag", zigzag, "0110") ]

tmOutput :: TM Int Char -> String -> String
tmOutput tm = output . last . run tm . initConfig tm

gate :: (Bool -> Bool -> Bool) -> String -> String -> String
gate g a b = gateResult (length a) (SC.orbit (gateSC g) (gateTape a b) !! (2 * length a + 2))

-- | Running the TM and converting agrees with converting and running the SC.
-- After the TM halts, the SC stays at a fixed point.
tmToSCCommutes :: TM Int Char -> String -> Int -> Bool
tmToSCCommutes tm input k = and (zipWith (==) (map configToSeq tmRun) scRun)
  where
    tmRun = take k (holdLast (run tm (initConfig tm input)))
    holdLast [c]      = repeat c
    holdLast (c : cs) = c : holdLast cs
    holdLast []       = []
    scRun = SC.orbit (tmToSC tm) (configToSeq (initConfig tm input))

-- | The TM of a shift computer, sampled whenever it is in state @Seek 0@,
-- follows the orbit of the shift computer.
scToTMCommutes :: Char -> SC Char -> Tape Char -> Int -> Bool
scToTMCommutes b sc s k = and (zipWith (==) sampled (take k (SC.orbit sc s)))
  where
    tm = scToTM b sc
    sampled = [ t | Just t <- map tmConfigToSeq (run tm (seqToTMConfig s)) ]

-- | Turing machine → shift computer → Turing machine still runs the original
-- machine.
roundTrip :: TM Int Char -> String -> Int -> Bool
roundTrip tm input k = and (zipWith (==) decoded (take k (run tm c0)))
  where
    c0  = initConfig tm input
    tm' = scToTM (Right (blankSym tm)) (tmToSC tm)
    decoded = [ c | Just c <- map (\c' -> tmConfigToSeq c' >>= seqToConfig) (run tm' (seqToTMConfig (configToSeq c0))) ]

-- | Mapping the encoded point with the square map gives the encoding of the
-- next sequence.
squareMapAgrees :: Eq a => [a] -> Letters a -> SC a -> Tape a -> Int -> Bool
squareMapAgrees alphabet ls sc s k = all ok (take k (SC.orbit sc s))
  where
    bs = blocks alphabet ls sc
    ok t = case applyBlocks (base alphabet) bs (encode alphabet t) of
      Just (x, y) -> let (x', y') = encode alphabet (SC.step sc t)
                     in abs (x - x') < 1e-9 && abs (y - y') < 1e-9
      Nothing     -> False

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (\(n, ok) -> putStrLn ((if ok then "  ok    " else "  FAIL  ") ++ n)) checks
  unless (all snd checks) exitFailure

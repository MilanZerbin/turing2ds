-- | Command line interface: run the examples and export them for the viewer.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)

import Conversion
import Examples
import Json
import qualified ShiftDynamics as SC
import ShiftDynamics (SC)
import Tape
import TuringMachines
import VisDynamics

-- | A named example: a Turing machine (which is also shown as a shift computer
-- via Moore's construction) or a shift computer.
data Example
  = TMExample String (TM Int Char) [Int] [Char]
    -- ^ description, machine, its states, its symbols
  | SCExample String (SC Char) [Char] (String -> Tape Char) (Int, Int)
    -- ^ description, shift computer, alphabet, input parser, cells to show

examples :: [(String, Example)]
examples =
  [ ("flipper",     TMExample "inverts a binary word, e.g. input 0110" flipper [0] "01_")
  , ("increment",   TMExample "adds one to a binary number, e.g. input 1011" incrementer [0, 1, 2] "01_")
  , ("busybeaver",  TMExample "3-state busy beaver, use input \"\"" busyBeaver3 [0 .. 3] "01")
  , ("zigzag",      TMExample "reversible 2-state machine, its map is a homeomorphism, e.g. input 0110" zigzag [0, 1] "01")
  , ("minsky",      TMExample "Minsky's universal (7,4) machine (input encoding still TODO)" minskyUTM [1 .. 7] "01yA")
  , ("moore",       SCExample "Moore's example 1, input like 0110.1011 ('.' marks the origin)"
                      mooreExample "01" (parseSeq '0') (-12, 12))
  , ("and",         SCExample "bitwise AND of two words, input like 1011,1101"
                      (gateSC (&&)) "01" parseGate (-3, 30))
  , ("xor",         SCExample "bitwise XOR of two words, input like 1011,1101"
                      (gateSC (/=)) "01" parseGate (-3, 30))
  ]

-- | A word with an optional @.@ before position 0, on a blank background.
parseSeq :: Char -> String -> Tape Char
parseSeq b s = case break (== '.') s of
  (l, '.' : r) -> Tape b (reverse l) r
  _            -> fromList b s

parseGate :: String -> Tape Char
parseGate s = let (a, b) = break (== ',') s in gateTape a (drop 1 b)

usage :: String
usage = unlines $
  [ "usage:"
  , "  turing2ds list"
  , "  turing2ds tm     NAME INPUT [STEPS]        run a Turing machine"
  , "  turing2ds sc     NAME INPUT [STEPS]        run a shift computer (Turing machines via Moore's construction)"
  , "  turing2ds export NAME INPUT STEPS FILE     write JSON for viewer/index.html"
  , ""
  , "examples:"
  ] ++ [ "  " ++ pad 12 n ++ describe e | (n, e) <- examples ]
  where
    pad k s = s ++ replicate (k - length s) ' '
    describe (TMExample d _ _ _)     = "TM: " ++ d
    describe (SCExample d _ _ _ _)   = "SC: " ++ d

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["list"]                        -> putStr usage
    ["tm", n, i]                    -> withExample n (runTM i 50)
    ["tm", n, i, k]                 -> withExample n (runTM i (read k))
    ["sc", n, i]                    -> withExample n (runSC i 50)
    ["sc", n, i, k]                 -> withExample n (runSC i (read k))
    ["export", n, i, k, file]       -> withExample n (export i (read k) file)
    _                               -> putStr usage >> exitFailure
  where
    withExample n act = maybe (putStrLn ("unknown example " ++ n) >> exitFailure) act (lookup n examples)

runTM :: String -> Int -> Example -> IO ()
runTM input k (TMExample _ tm _ _) = do
  let cs = take (k + 2) (run tm (initConfig tm input))
      width = length input + 8
  mapM_ (putStrLn . renderConfig show pure (-width) width) (take (k + 1) cs)
  putStrLn $ if length cs <= k + 1
    then "halted after " ++ show (length cs - 1) ++ " steps, output: " ++ output (last cs)
    else "still running after " ++ show k ++ " steps"
runTM _ _ _ = putStrLn "not a Turing machine; use 'sc'" >> exitFailure

runSC :: String -> Int -> Example -> IO ()
runSC input k ex = case ex of
  TMExample _ tm _ _ ->
    let width = length input + 8
    in putStr (SC.renderOrbit showCell (-width) width
                 (take (k + 1) (SC.orbit (tmToSC tm) (configToSeq (initConfig tm input)))))
  SCExample _ sc _ parse (from, to) ->
    putStr (SC.renderOrbit pure from to (take (k + 1) (SC.orbit sc (parse input))))

export :: String -> Int -> FilePath -> Example -> IO ()
export input k file ex = do
  writeFile file (encodeJSON json)
  putStrLn ("wrote " ++ file)
  where
    json = case ex of
      TMExample d tm qs as ->
        let width = length input + 8
        in exportJSON d showCell (tmAlphabet qs as) (tmLetters qs as) (tmToSC tm) (-width, width)
             (take (k + 1) (SC.orbit (tmToSC tm) (configToSeq (initConfig tm input))))
             `withField` ("tm", exportTM (('q' :) . show) pure qs as 3 tm cs [0 .. length cs - 1])
        where cs = take (k + 1) (run tm (initConfig tm input))
      SCExample d sc alphabet parse cells ->
        exportJSON d pure alphabet (allLetters alphabet) sc cells (take (k + 1) (SC.orbit sc s))
          `withField` ("tm", exportTM showPhase pure (reachable alphabet tm) alphabet 3 tm cs marks)
        where
          s  = parse input
          -- the Turing machine simulating the shift computer, for k of its steps
          tm = scToTM (blank s) sc
          full  = run tm (seqToTMConfig s)
          marks = take (k + 1) [ i | (i, Config (Seek 0) _) <- zip [0 ..] full ]
          cs | length marks <= k = full                   -- halted earlier
             | otherwise         = take (last marks + 1) full

-- | Add a field to a JSON object.
withField :: JSON -> (String, JSON) -> JSON
withField (JObj kv) f = JObj (kv ++ [f])
withField j _         = j

-- | States of 'scToTM', in a short form.
showPhase :: Phase Char -> String
showPhase (Seek p)          = "seek " ++ show p
showPhase (Reading p ws)    = "read " ++ show p ++ " " ++ reverse ws
showPhase (Writing p xs f)  = "write " ++ show p ++ " " ++ xs ++ " " ++ show f
showPhase (Return p)        = "return " ++ show p

-- | Cells of a Turing machine's shift computer: states in angle brackets.
showCell :: Either Int Char -> String
showCell = either (\q -> "<" ++ show q ++ ">") pure

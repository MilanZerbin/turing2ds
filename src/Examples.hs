-- | Example Turing machines and shift computers.
--
-- All Turing machines here have states 'Int' and symbols 'Char', and all
-- shift computers have alphabet 'Char', so they can share one command line
-- interface.
module Examples
  ( -- * Turing machines
    flipper
  , incrementer
  , busyBeaver3
  , minskyUTM
  , zigzag
    -- * Shift computers
  , mooreExample
  , gateSC
  , gateTape
  , gateResult
  , universalSC
    -- * Alphabets
  , tmAlphabet
  ) where

import Conversion (tmToSC)
import ShiftDynamics (SC (..))
import Tape
import TuringMachines

------------------------------------------------------------------------------
-- Turing machines

-- | Inverts a binary word: walks right, flipping each bit, and halts at the
-- first blank.
flipper :: TM Int Char
flipper = fromTable 0 '_'
  [ ((0, '0'), (0, '1', R))
  , ((0, '1'), (0, '0', R))
  ]

-- | Adds one to a binary number (most significant bit first, head on its
-- first bit).  State 0 walks to the right end, state 1 propagates the carry,
-- state 2 halts.
incrementer :: TM Int Char
incrementer = fromTable 0 '_'
  [ ((0, '0'), (0, '0', R))
  , ((0, '1'), (0, '1', R))
  , ((0, '_'), (1, '_', L))
  , ((1, '1'), (1, '0', L))
  , ((1, '0'), (2, '1', S))
  , ((1, '_'), (2, '1', S))
  ]

-- | A 3-state, 2-symbol busy beaver (states A, B, C = 0, 1, 2; halt = 3).  On
-- the empty tape it writes six 1s and halts after 14 steps.
busyBeaver3 :: TM Int Char
busyBeaver3 = fromTable 0 '0'
  [ ((0, '0'), (1, '1', R)), ((0, '1'), (3, '1', R))
  , ((1, '0'), (2, '0', R)), ((1, '1'), (1, '1', R))
  , ((2, '0'), (2, '1', L)), ((2, '1'), (0, '1', L))
  ]

-- | Minsky's universal Turing machine with 7 states and 4 symbols
-- (M. Minsky, /Computation: Finite and Infinite Machines/, 1967, §14.8).
-- The symbols are @0@ (blank), @1@, @y@ and @A@.  The machine halts in state 3
-- reading @0@.  The table was checked against two independent transcriptions:
-- M. Margenstern, arXiv:1304.6316, Table 4, and arXiv:cond-mat/9409080, Table 1.
--
-- It simulates 2-tag systems: the productions are encoded on the left of the
-- tape and the word on the right.
--
-- TODO: the exact input encoding and the start state are still missing (see
-- Minsky §14.8 or Margenstern §2.2).  Until then the start state is 1.
minskyUTM :: TM Int Char
minskyUTM = fromTable 1 '0'
  [ ((q, a), (q', w, m))
  | (q, row) <- zip [1 ..] table
  , (a, Just (w, m, q')) <- zip "01yA" row
  ]
  where
    table =
      --   reads 0              reads 1              reads y              reads A
      [ [ Just ('0', L, 1), Just ('1', L, 2), Just ('0', L, 1), Just ('1', L, 1) ]
      , [ Just ('y', R, 2), Just ('A', R, 2), Just ('0', L, 1), Just ('y', R, 6) ]
      , [ Nothing         , Just ('A', L, 3), Just ('y', L, 3), Just ('1', L, 4) ]
      , [ Just ('y', R, 5), Just ('1', L, 7), Just ('y', L, 4), Just ('1', L, 4) ]
      , [ Just ('y', L, 3), Just ('A', R, 5), Just ('y', R, 5), Just ('1', R, 5) ]
      , [ Just ('A', L, 3), Just ('A', R, 6), Just ('y', R, 6), Just ('1', R, 6) ]
      , [ Just ('y', R, 6), Just ('1', R, 7), Just ('0', R, 7), Just ('0', R, 2) ]
      ]

-- | A small reversible machine on @{0, 1}@ (0 is the blank) that never halts.
-- State A writes 1 and moves right over a 0; on a 1 it writes 0 and turns
-- left in state B.  State B mirrors this.
--
-- It is reversible: every transition into A moves right, every transition
-- into B moves left, and the symbols they write differ.  So the previous
-- configuration can be read off the cell behind the head, and the global
-- transition function is a bijection.  Its square map (restricted to valid
-- configurations, see 'VisDynamics.tmLetters') is therefore an
-- area-preserving homeomorphism of the Cantor set.
zigzag :: TM Int Char
zigzag = fromTable 0 '0'
  [ ((0, '0'), (0, '1', R)), ((0, '1'), (1, '0', L))
  , ((1, '0'), (1, '1', L)), ((1, '1'), (0, '0', R))
  ]

-- TODO: a reversible universal Turing machine (e.g. Morita–Yamaguchi, 17
-- states and 5 symbols, MCU 2007), as used by Cardona et al.  Its shift
-- computer is a bijection, so its square map is an area-preserving
-- homeomorphism of the Cantor set.

------------------------------------------------------------------------------
-- Shift computers

-- | Example 1 from Moore's paper, on the alphabet @{0, 1}@.  It looks only at
-- position -1, flips it, and shifts left if it was 1 and right if it was 0.
mooreExample :: SC Char
mooreExample = SC
  { lo = -1, hi = -1
  , shiftF   = \w -> if w == "1" then 1 else -1
  , rewriteG = map flipBit
  }
  where flipBit c = if c == '0' then '1' else '0'

-- | A shift computer that applies a logic gate bitwise to two words.  The
-- input sits on the tape as triplets @(flag, a, b)@ (see 'gateTape').
--
-- * While the triplet at positions 0..2 has flag 1, replace it by
--   @(0, x, ¬x)@ with @x = a ⊛ b@, and shift right by 3.
-- * When the flag is 0, shift back left by 3 as long as the triplet to the
--   left has two different entries, i.e. was already processed.
--
-- When it is done, it sits at the origin again (a fixed point), and the
-- results are in cells 1, 4, 7, … (see 'gateResult').
gateSC :: (Bool -> Bool -> Bool) -> SC Char
gateSC gate = SC { lo = -2, hi = 2, shiftF = f, rewriteG = g }
  where
    f [m2, m1, flag, _, _]
      | flag == '1' = 3
      | m1 /= m2    = -3
    f _ = 0
    g [m2, m1, '1', a, b] = let x = gate (a == '1') (b == '1')
                            in [m2, m1, '0', bit x, bit (not x)]
    g w = w
    bit x = if x then '1' else '0'

-- | The start sequence for 'gateSC': the triplets @(1, aᵢ, bᵢ)@ from position
-- 0 on.  The shorter word is padded with 0s on the left.
gateTape :: String -> String -> Tape Char
gateTape a b = fromList '0' (concat [['1', x, y] | (x, y) <- zip (pad a) (pad b)])
  where n = max (length a) (length b)
        pad w = replicate (n - length w) '0' ++ w

-- | Read off the result of 'gateSC' for words of length @n@.
gateResult :: Int -> Tape Char -> String
gateResult n s = [cell (3 * i + 1) s | i <- [0 .. n - 1]]

-- | The universal shift computer: Moore's construction applied to
-- 'minskyUTM'.
universalSC :: SC (Either Int Char)
universalSC = tmToSC minskyUTM

------------------------------------------------------------------------------
-- Alphabets

-- | The alphabet @Q ∪ Σ@ of the shift computer of a Turing machine (see
-- 'tmToSC'), given its states and symbols.
tmAlphabet :: [q] -> [a] -> [Either q a]
tmAlphabet qs as = map Left qs ++ map Right as

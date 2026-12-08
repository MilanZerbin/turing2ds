-- | Conversions between Turing machines and shift computers.
--
-- * 'tmToSC' is Moore's construction: every Turing machine is a shift
--   computer whose window has width 3.
-- * 'scToTM' goes the other way: a Turing machine that simulates a shift
--   computer step by step.
--
-- Each conversion comes with a map on configurations, and the simulation
-- commutes with it.  The test suite checks this.
module Conversion
  ( -- * Turing machine → shift computer
    tmToSC
  , configToSeq
  , seqToConfig
    -- * Shift computer → Turing machine
  , Phase (..)
  , scToTM
  , seqToTMConfig
  , tmConfigToSeq
  ) where

import ShiftDynamics (SC (..))
import Tape
import TuringMachines

------------------------------------------------------------------------------
-- Turing machine → shift computer

-- | Moore's construction.  The alphabet of the shift computer is the disjoint
-- union @Q ∪ Σ@ (@Left@ = state, @Right@ = tape symbol).  The configuration in
-- state @q@ with tape @… t₋₁ [t₀] t₁ …@ becomes the sequence
--
-- > … t₋₁ . q t₀ t₁ …
--
-- so the state sits at position 0, just left of the scanned symbol.  The
-- window is @-1..1@.  If it reads @t₋₁ q t₀@ and @δ(q, t₀) = (q', t₀', d)@,
-- the shift computer writes
--
-- > d = R:  t₋₁ t₀' q'    and shifts by +1
-- > d = L:  q' t₋₁ t₀'    and shifts by -1
-- > d = S:  t₋₁ q' t₀'    and does not shift
--
-- so that the state again sits just left of the head cell.  Every other
-- window (including a halting one) is left unchanged, so halting
-- configurations become fixed points.
tmToSC :: TM q a -> SC (Either q a)
tmToSC tm = SC { lo = -1, hi = 1, shiftF = f, rewriteG = g }
  where
    f w = maybe 0 (\(_, _, d) -> moveOffset d) (transition w)
    g w = case (w, transition w) of
      ([l, _, _], Just (q', t', R)) -> [l, Right t', Left q']
      ([l, _, _], Just (q', t', L)) -> [Left q', l, Right t']
      ([l, _, _], Just (q', t', S)) -> [l, Left q', Right t']
      _                             -> w
    transition [Right _, Left q, Right t] = delta tm q t
    transition _                          = Nothing

-- | Encode a configuration as a sequence for 'tmToSC'.
configToSeq :: Config q a -> Tape (Either q a)
configToSeq (Config q (Tape b l r)) = Tape (Right b) (map Right l) (Left q : map Right r)

-- | Decode a sequence of 'tmToSC'.  Fails if position 0 does not hold a
-- state.
seqToConfig :: Tape (Either q a) -> Maybe (Config q a)
seqToConfig (Tape (Right b) l (Left q : r)) =
  (\l' r' -> Config q (Tape b l' r')) <$> traverse symbol l <*> traverse symbol r
  where symbol = either (const Nothing) Just
seqToConfig _ = Nothing

------------------------------------------------------------------------------
-- Shift computer → Turing machine

-- | States of the Turing machine built by 'scToTM'.  Each one records the
-- head position relative to the origin of the simulated shift computer.
data Phase a
  = Seek Int              -- ^ head at this offset, walking to the window's left end
  | Reading Int [a]       -- ^ head at this offset, symbols read so far (reversed)
  | Writing Int [a] Int   -- ^ head at this offset, symbols still to write (right to left), shift F
  | Return Int            -- ^ head at this offset from the new origin, walking back
  deriving (Eq, Show)

-- | A Turing machine that simulates a shift computer.  The tape is the
-- sequence and the head marks its origin.  One step of the shift computer
-- works like this:
--
-- 1. walk to the left end of the window,
-- 2. read the window from left to right, keeping it in the state,
-- 3. write @G(w)@ from right to left,
-- 4. walk to the new origin, at offset @F(w)@.
--
-- The Turing machine is back in state @'Seek' 0@ exactly when the shift
-- computer has done one more step.  It halts when the shift computer reaches
-- a fixed point (@G(w) = w@ and @F(w) = 0@).  Only finitely many states are
-- reachable, because the window is finite.
scToTM :: Eq a => a -> SC a -> TM (Phase a) a
scToTM b sc = TM { delta = d, startState = Seek 0, blankSym = b }
  where
    d (Seek p) a
      | p < lo sc = Just (Seek (p + 1), a, R)
      | p > lo sc = Just (Seek (p - 1), a, L)
      | otherwise = d (Reading p []) a
    d (Reading p ws) a
      | p < hi sc = Just (Reading (p + 1) ws', a, R)
      | w' == w && f == 0 = Nothing                -- fixed point: halt
      | otherwise = d (Writing p (reverse w') f) a
      where ws' = a : ws
            w   = reverse ws'
            w'  = rewriteG sc w
            f   = shiftF sc w
    d (Writing p [x] f) _      = Just (towards (p - f), x, S)
    d (Writing p (x : xs) f) _ = Just (Writing (p - 1) xs f, x, L)
    d (Writing _ [] _) _       = Nothing             -- unreachable: windows are non-empty
    d (Return p) a
      | p > 0     = Just (towards (p - 1), a, L)
      | otherwise = Just (towards (p + 1), a, R)
    -- the state for a head at offset p from the new origin
    towards 0 = Seek 0
    towards p = Return p

-- | The start configuration of 'scToTM' for a sequence: the tape is the
-- sequence itself.
seqToTMConfig :: Tape a -> Config (Phase a) a
seqToTMConfig = Config (Seek 0)

-- | Read back the sequence once the simulation is between two steps (state
-- @'Seek' 0@).
tmConfigToSeq :: Config (Phase a) a -> Maybe (Tape a)
tmConfigToSeq (Config (Seek 0) t) = Just t
tmConfigToSeq _                   = Nothing

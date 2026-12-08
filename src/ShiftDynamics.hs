-- | Moore's generalized shifts ("shift computers").
--
-- A shift computer acts on bi-infinite sequences @s ∈ A^ℤ@.  It looks only at
-- a finite window of positions @lo..hi@ (Moore's domain of dependence, which
-- we also use as the domain of effect), and is given by two functions of the
-- word @w@ it sees there:
--
-- * @F(w) ∈ ℤ@, the shift, and
-- * @G(w) ∈ A^(hi-lo+1)@, the word that replaces @w@.
--
-- One step is
--
-- > s ↦ σ^F(w) (s ⊕ G(w))
--
-- that is, overwrite the window with @G(w)@, then shift by @F(w)@.  The new
-- position 0 is the old position @F(w)@.  See C. Moore, /Unpredictability and
-- undecidability in dynamical systems/, PRL 64 (1990), and /Generalized
-- shifts/, Nonlinearity 4 (1991).
module ShiftDynamics
  ( SC (..)
  , window
  , step
  , orbit
  , renderOrbit
  ) where

import Tape

data SC a = SC
  { lo      :: Int          -- ^ leftmost position of the window
  , hi      :: Int          -- ^ rightmost position of the window
  , shiftF  :: [a] -> Int   -- ^ F: how far to shift
  , rewriteG :: [a] -> [a]  -- ^ G: new contents of the window (same length)
  }

-- | The word in the window of a sequence.
window :: SC a -> Tape a -> [a]
window sc = readRange (lo sc) (hi sc)

-- | One step of the shift computer.
step :: SC a -> Tape a -> Tape a
step sc s = shift (shiftF sc w) (writeAt (lo sc) (rewriteG sc w) s)
  where w = window sc s

-- | The infinite forward orbit of a sequence.
orbit :: SC a -> Tape a -> [Tape a]
orbit sc = iterate (step sc)

-- | Show positions @from..to@ of each sequence, one line per step.
renderOrbit :: (a -> String) -> Int -> Int -> [Tape a] -> String
renderOrbit sh from to = unlines . map (render sh from to)

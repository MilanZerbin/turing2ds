-- | Shift computers as piecewise affine maps of the unit square.
--
-- Following Moore (1991) and Cardona–Miranda–Peralta-Salas–Presas,
-- /Constructing Turing complete Euler flows in dimension 3/ (PNAS 2021,
-- arXiv:2012.12828, §5), a sequence @s@ over an alphabet with @n@ letters is
-- a point of a Cantor set in the unit square:
--
-- > x = Σ_{i≥1} d(s₋ᵢ) b^(-i)        (left half,  read away from the origin)
-- > y = Σ_{i≥0} d(sᵢ)  b^(-i-1)      (right half, read away from the origin)
--
-- Here @b = 2n-1@ and the digit of the k-th letter (counting from 0) is
-- @d = 2k@.  For a binary alphabet this is the usual square ternary Cantor
-- set C×C.  The odd digits are never used, so these are the gaps of the
-- Cantor set.
--
-- Fixing the cells in a window @lo..hi@ (with @lo ≤ -1@ and @hi ≥ 0@) picks
-- out a rectangular /block/ of size @b^lo × b^(-hi-1)@.  On each block the
-- shift computer acts by a translation (for the rewrite G) followed by a
-- scaling @(x, y) ↦ (b^(-F) x, b^F y)@ (for the shift F).  This map preserves
-- area.  The window is enlarged until every map is affine on its whole block:
-- it must contain -1 and 0, and every cell that a shift moves across the
-- origin.
--
-- The map lives on an invariant subset given by 'Letters': which letters may
-- sit at position 0 and which everywhere else.  For a plain shift computer
-- this is everything.  For the shift computer of a Turing machine it must be
-- the valid configurations only (a state at 0, tape symbols elsewhere):
-- sequences with no state or several states are fixed by 'Conversion.tmToSC'
-- but are hit by valid steps (e.g. @l . q t p@ with a second state @p@ moves
-- to the fixed point @t' . q' p@), so on all of @(Q ∪ Σ)^ℤ@ the map is never
-- injective.  On the valid configurations it is a bijection exactly when the
-- Turing machine is reversible (and does not halt); 'overlaps' checks this.
module VisDynamics
  ( Rect (..)
  , Block (..)
  , Letters (..)
  , allLetters
  , tmLetters
  , base
  , encode
  , blocks
  , overlaps
  , applyBlocks
  , exportJSON
  , exportTM
  ) where

import Data.List (elemIndex, find)
import Data.Maybe (fromMaybe)

import Json
import ShiftDynamics (SC (..))
import qualified ShiftDynamics as SC
import Tape
import TuringMachines (Config (..), TM (..), moveOffset)

-- | The invariant set the map is drawn on: the sequences with a letter of
-- 'atOrigin' at position 0 and letters of 'elsewhere' at all other positions.
data Letters a = Letters
  { atOrigin  :: [a]
  , elsewhere :: [a]
  }

-- | No restriction: all sequences over the alphabet.
allLetters :: [a] -> Letters a
allLetters as = Letters as as

-- | The valid configurations of 'Conversion.tmToSC': a state at position 0
-- and tape symbols everywhere else.
tmLetters :: [q] -> [a] -> Letters (Either q a)
tmLetters qs as = Letters (map Left qs) (map Right as)

-- | An axis-parallel rectangle: lower-left corner, width and height.
data Rect = Rect { rx, ry, rw, rh :: Double }
  deriving (Show)

-- | One piece of the piecewise affine map.
data Block a = Block
  { word     :: [a]   -- ^ the cells that are fixed on the block
  , wordFrom :: Int   -- ^ position of the first cell of 'word'
  , domain   :: Rect  -- ^ the block itself
  , image    :: Rect  -- ^ its image under the shift computer
  , shiftBy  :: Int   -- ^ F on this block
  , identity :: Bool  -- ^ whether the shift computer does nothing here
  }

-- | The base @b = 2n-1@ of the Cantor set for an alphabet with @n@ letters.
base :: [a] -> Double
base alphabet = fromIntegral (2 * length alphabet - 1)

-- | The digit of a letter: twice its index in the alphabet.
digit :: Eq a => [a] -> a -> Double
digit alphabet a = 2 * fromIntegral (fromMaybe err (elemIndex a alphabet))
  where err = error "VisDynamics.digit: letter not in alphabet"

-- | The point of the unit square encoding a sequence.  Only enough digits for
-- double precision are used.
encode :: Eq a => [a] -> Tape a -> (Double, Double)
encode alphabet s =
  ( sum [ digit alphabet (cell (-i) s) * b ^^ negate i       | i <- [1 .. depth] ]
  , sum [ digit alphabet (cell i s)    * b ^^ negate (i + 1) | i <- [0 .. depth - 1] ] )
  where b = base alphabet
        depth = ceiling (16 / logBase 10 b) :: Int

-- | The blocks of a shift computer, one for each word in the enlarged window
-- that is allowed by the 'Letters'.  The number of blocks grows exponentially
-- with the width of the window, so keep the alphabet and window small.
--
-- Each block is a whole cylinder rectangle; only the points with allowed
-- letters outside the window belong to the invariant set.
blocks :: Eq a => [a] -> Letters a -> SC a -> [Block a]
blocks alphabet ls sc = map block (mapM letters [lo' .. hi'])
  where
    b  = base alphabet
    fs = map (shiftF sc) (sequence (replicate (hi sc - lo sc + 1) alphabet))
    lo' = minimum (lo sc : -1 : fs)
    hi' = maximum (hi sc : 0 : map (subtract 1) fs)
    letters i = if i == 0 then atOrigin ls else elsewhere ls
    firstLetter = case alphabet of
      (a : _) -> a
      []      -> error "VisDynamics.blocks: empty alphabet"

    block w = Block
      { word = w, wordFrom = lo'
      , domain = Rect x  y  (b ^^ lo')       (b ^^ negate (hi' + 1))
      , image  = Rect x' y' (b ^^ (lo' - f)) (b ^^ (f - hi' - 1))
      , shiftBy = f
      , identity = f == 0 && rewriteG sc v == v
      }
      where
        -- The lower-left corner of the block is the sequence that is
        -- the first letter everywhere outside the window.
        corner   = writeAt lo' w (fromList firstLetter [])
        v        = SC.window sc corner
        f        = shiftF sc v
        (x, y)   = encode alphabet corner
        (x', y') = encode alphabet (SC.step sc corner)

-- | The pairs of blocks whose images overlap (a fixed block is its own
-- image).  The map is injective on the invariant set exactly when there are
-- none: images are cylinders, so two of them that overlap at all share
-- points of the invariant set.
overlaps :: [Block a] -> [(Block a, Block a)]
overlaps bs = [ (p, q) | (i, p) <- ibs, (j, q) <- ibs, i < j, meet (image p) (image q) ]
  where
    ibs = zip [0 :: Int ..] bs
    meet (Rect x y w h) (Rect x' y' w' h') = open x w x' w' && open y h y' h'
    -- Corners are sums of powers of b, so allow for rounding.
    open a l a' l' = let e = 1e-9 * min l l' in a < a' + l' - e && a' < a + l - e

-- | Apply the piecewise affine map to a point, if it lies in some block.
applyBlocks :: Double -> [Block a] -> (Double, Double) -> Maybe (Double, Double)
applyBlocks b bs (x, y) = do
  Block { domain = d, image = i, shiftBy = f } <- find (inside . domain) bs
  pure (rx i + (x - rx d) * b ^^ negate f, ry i + (y - ry d) * b ^^ f)
  where
    -- A point whose digits are all maximal from some place on lies exactly on
    -- the edge of its block, so allow for rounding.  Blocks are separated by
    -- gaps at least as wide as themselves, so this cannot pick a wrong block.
    inside (Rect x0 y0 w h) = within x0 w x && within y0 h y
    within a len v = a - 1e-9 * len <= v && v <= a + len + 1e-9 * len

-- | Everything the viewer needs: the alphabet, the rules of the shift
-- computer, the blocks of the map (with the digits of the invariant set and
-- the number of overlapping images) and an orbit (each sequence shown as text
-- and as a point).
exportJSON :: Eq a
           => String          -- ^ title
           -> (a -> String)   -- ^ how to show a letter
           -> [a]             -- ^ alphabet
           -> Letters a       -- ^ the invariant set to draw the map on
           -> SC a
           -> (Int, Int)      -- ^ range of cells to show in the space-time diagram
           -> [Tape a]        -- ^ orbit
           -> JSON
exportJSON title sh alphabet ls sc (from, to) orb = JObj
  [ ("title",    JStr title)
  , ("base",     JNum (base alphabet))
  , ("alphabet", JArr (map (JStr . sh) alphabet))
  , ("window",   JArr [JInt (lo sc), JInt (hi sc)])
  , ("rules",    JArr (map jRule rules))
  , ("cells",    JArr [JInt from, JInt to])
  , ("digits",   JObj [ ("origin",    JArr (map (JNum . digit alphabet) (atOrigin ls)))
                        , ("elsewhere", JArr (map (JNum . digit alphabet) (elsewhere ls))) ])
  , ("blocks",   JArr (map jBlock bs))
  , ("overlaps", JInt (length (overlaps bs)))
  , ("orbit",    JArr (map jSeq orb))
  ]
  where
    bs = blocks alphabet ls sc
    -- Every window word on which the shift computer does something.
    rules = [ (w, rewriteG sc w, shiftF sc w)
            | w <- sequence (replicate (hi sc - lo sc + 1) alphabet)
            , shiftF sc w /= 0 || rewriteG sc w /= w ]
    jRule (w, g, f) = JObj
      [ ("word",  JArr (map (JStr . sh) w))
      , ("write", JArr (map (JStr . sh) g))
      , ("shift", JInt f) ]
    jRect (Rect x y w h) = JArr (map JNum [x, y, w, h])
    jBlock bl = JObj
      [ ("word",     JArr (map (JStr . sh) (word bl)))
      , ("from",     JInt (wordFrom bl))
      , ("domain",   jRect (domain bl))
      , ("image",    jRect (image bl))
      , ("shift",    JInt (shiftBy bl))
      , ("identity", JBool (identity bl))
      ]
    jSeq s = let (x, y) = encode alphabet s
             in JObj [ ("cells", JArr [JStr (sh (cell i s)) | i <- [from .. to]])
                     , ("point", JArr [JNum x, JNum y]) ]

-- | A Turing machine and one of its runs, for the viewer.  The run is a list
-- of configurations as returned by 'TuringMachines.run'.  There the head is
-- always at position 0 of the tape; here we follow the head instead, so that
-- the tape stays put and the head moves.  Cells are numbered from the start
-- position of the head.
--
-- The marks say which configurations of the run belong to the steps of the
-- shift computer shown next to it: one per step for Moore's construction,
-- and the start of each simulated step for 'Conversion.scToTM'.
exportTM :: Eq a
         => (q -> String)  -- ^ how to show a state
         -> (a -> String)  -- ^ how to show a symbol
         -> [q]            -- ^ states
         -> [a]            -- ^ symbols
         -> Int            -- ^ extra cells to show on each side
         -> TM q a
         -> [Config q a]   -- ^ the run
         -> [Int]          -- ^ marks: indices into the run
         -> JSON
exportTM shQ shA qs as margin tm cs marks = JObj
  [ ("states",  JArr (map (JStr . shQ) qs))
  , ("symbols", JArr (map (JStr . shA) as))
  , ("blank",   JStr (shA (blankSym tm)))
  , ("table",   JArr [ JObj [ ("state", JStr (shQ q)), ("read", JStr (shA a))
                            , ("next", JStr (shQ q')), ("write", JStr (shA a'))
                            , ("move", JStr (show m)) ]
                     | q <- qs, a <- as, Just (q', a', m) <- [delta tm q a] ])
  , ("cells",   JArr [JInt from, JInt to])
  , ("run",     JArr (zipWith jConfig heads cs))
  , ("marks",   JArr (map JInt marks))
  ]
  where
    heads = scanl (+) 0 (map (maybe 0 moveOffset . move) cs)
    move (Config q t) = (\(_, _, m) -> m) <$> delta tm q (cell 0 t)
    used (Config _ (Tape _ _ r)) = length r
    from = minimum heads - margin
    to   = maximum (zipWith (\h c -> h + used c) heads cs) + margin
    jConfig h (Config q t) = JObj
      [ ("state", JStr (shQ q))
      , ("head",  JInt h)
      , ("cells", JArr [JStr (shA (cell (i - h) t)) | i <- [from .. to]]) ]

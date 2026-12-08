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
module VisDynamics
  ( Rect (..)
  , Block (..)
  , base
  , encode
  , blocks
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

-- | The blocks of a shift computer, one for each word in the enlarged window.
-- The number of blocks is @n^width@, so keep the alphabet and window small.
blocks :: Eq a => [a] -> SC a -> [Block a]
blocks alphabet sc = map block (wordsOf (hi' - lo' + 1))
  where
    b  = base alphabet
    fs = map (shiftF sc) (wordsOf (hi sc - lo sc + 1))
    lo' = minimum (lo sc : -1 : fs)
    hi' = maximum (hi sc : 0 : map (subtract 1) fs)
    wordsOf k = sequence (replicate k alphabet)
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
-- computer, the blocks of the map and an orbit (each sequence shown as text
-- and as a point).
exportJSON :: Eq a
           => String          -- ^ title
           -> (a -> String)   -- ^ how to show a letter
           -> [a]             -- ^ alphabet
           -> SC a
           -> (Int, Int)      -- ^ range of cells to show in the space-time diagram
           -> [Tape a]        -- ^ orbit
           -> JSON
exportJSON title sh alphabet sc (from, to) orb = JObj
  [ ("title",    JStr title)
  , ("base",     JNum (base alphabet))
  , ("alphabet", JArr (map (JStr . sh) alphabet))
  , ("window",   JArr [JInt (lo sc), JInt (hi sc)])
  , ("rules",    JArr (map jRule rules))
  , ("cells",    JArr [JInt from, JInt to])
  , ("blocks",   JArr (map jBlock (blocks alphabet sc)))
  , ("orbit",    JArr (map jSeq orb))
  ]
  where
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

-- | Bi-infinite sequences with finite support.
--
-- Both a Turing machine tape and the state of a shift computer are
-- bi-infinite sequences @… s₋₂ s₋₁ . s₀ s₁ s₂ …@ that differ from a blank
-- symbol in only finitely many places.  We store them as a zipper around
-- position 0:
--
-- > Tape b [s₋₁, s₋₂, …] [s₀, s₁, …]
--
-- Every cell not stored explicitly holds the blank symbol @b@.  For a Turing
-- machine, position 0 is the cell under the head.
module Tape
  ( Tape (..)
  , fromList
  , cell
  , readRange
  , writeAt
  , shift
  , render
  ) where

data Tape a = Tape
  { blank  :: a    -- ^ symbol in every cell not stored explicitly
  , lefts  :: [a]  -- ^ cells at positions -1, -2, … (nearest first)
  , rights :: [a]  -- ^ cells at positions 0, 1, …   (nearest first)
  }

-- | Two tapes are equal if they agree in every cell.
instance Eq a => Eq (Tape a) where
  Tape b l r == Tape b' l' r' =
    b == b' && trim b l == trim b' l' && trim b r == trim b' r'
    where trim x = reverse . dropWhile (== x) . reverse

instance Show a => Show (Tape a) where
  show (Tape b l r) = "Tape " ++ show b ++ " " ++ show (reverse l) ++ " . " ++ show r

-- | A tape with the given word at positions 0, 1, … and blanks elsewhere.
fromList :: a -> [a] -> Tape a
fromList b = Tape b []

-- | The symbol at a position.
cell :: Int -> Tape a -> a
cell i (Tape b l r)
  | i >= 0    = index i r
  | otherwise = index (-i - 1) l
  where index k xs = case drop k xs of
          (x : _) -> x
          []      -> b

-- | The symbols at positions @lo, lo+1, …, hi@.
readRange :: Int -> Int -> Tape a -> [a]
readRange lo hi t = [cell i t | i <- [lo .. hi]]

-- | Overwrite the cells starting at a position with the given word.
writeAt :: Int -> [a] -> Tape a -> Tape a
writeAt i ws t = foldl (\t' (j, w) -> set j w t') t (zip [i ..] ws)
  where
    set j w (Tape b l r)
      | j >= 0    = Tape b l (replace j w b r)
      | otherwise = Tape b (replace (-j - 1) w b l) r
    replace k w b xs = let (pre, post) = splitAt k (xs ++ replicate (k + 1 - length xs) b)
                       in pre ++ w : drop 1 post

-- | The shift map σⁿ: the new position 0 is the old position @n@.
--
-- For a Turing machine this moves the head @n@ cells to the right.
shift :: Int -> Tape a -> Tape a
shift n t@(Tape b l r)
  | n > 0 = shift (n - 1) (case r of
                             (x : xs) -> Tape b (x : l) xs
                             []       -> Tape b (b : l) [])
  | n < 0 = shift (n + 1) (case l of
                             (x : xs) -> Tape b xs (x : r)
                             []       -> Tape b [] (b : r))
  | otherwise = t

-- | Show positions @lo..hi@, with a @.@ in front of position 0.
render :: (a -> String) -> Int -> Int -> Tape a -> String
render sh lo hi t =
  concat [ (if i == 0 then "." else "") ++ sh (cell i t) | i <- [lo .. hi] ]

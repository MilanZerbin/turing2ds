-- | Single-tape Turing machines.
--
-- A Turing machine has states @q@ and tape symbols @a@, one of which is the
-- blank.  It is given by a transition function
--
-- > δ : Q × Σ → Q × Σ × {L, S, R}
--
-- which may be undefined (@Nothing@).  The machine halts when it reaches a
-- state and symbol for which δ is undefined.
module TuringMachines
  ( Move (..)
  , TM (..)
  , Config (..)
  , fromTable
  , moveOffset
  , initConfig
  , step
  , run
  , reachable
  , output
  , renderConfig
  ) where

import Tape

-- | Head movement: left, stay, right.
data Move = L | S | R
  deriving (Eq, Show)

data TM q a = TM
  { delta     :: q -> a -> Maybe (q, a, Move)
    -- ^ transition function; @Nothing@ means halt
  , startState :: q
  , blankSym   :: a
  }

-- | A configuration is the current state together with the tape.  The head is
-- always at position 0 of the tape.
data Config q a = Config
  { state :: q
  , tape  :: Tape a
  } deriving (Eq, Show)

-- | A machine given by its transition table.  Missing entries halt.
fromTable :: (Eq q, Eq a)
          => q                          -- ^ start state
          -> a                          -- ^ blank symbol
          -> [((q, a), (q, a, Move))]   -- ^ @((state, read), (new state, write, move))@
          -> TM q a
fromTable q0 b table = TM { delta = curry (`lookup` table), startState = q0, blankSym = b }

-- | How far the head moves, as an offset on the tape.
moveOffset :: Move -> Int
moveOffset L = -1
moveOffset S = 0
moveOffset R = 1

-- | Start configuration: the input is written from the head position to the
-- right, and the machine is in its start state.
initConfig :: TM q a -> [a] -> Config q a
initConfig tm input = Config (startState tm) (fromList (blankSym tm) input)

-- | One step of the machine, or @Nothing@ if it halts.
step :: TM q a -> Config q a -> Maybe (Config q a)
step tm (Config q t) = do
  (q', a', m) <- delta tm q (cell 0 t)
  pure (Config q' (shift (moveOffset m) (writeAt 0 [a'] t)))

-- | All configurations of a run, starting with the given one.  The list is
-- finite exactly when the machine halts.
run :: TM q a -> Config q a -> [Config q a]
run tm c = c : maybe [] (run tm) (step tm c)

-- | The states reachable from the start state, in the order they are found.
-- Only terminates if there are finitely many.
reachable :: Eq q => [a] -> TM q a -> [q]
reachable symbols tm = go [startState tm] []
  where
    go [] seen = reverse seen
    go (q : todo) seen
      | q `elem` seen = go todo seen
      | otherwise     = go (todo ++ next q) (q : seen)
    next q = [ q' | a <- symbols, Just (q', _, _) <- [delta tm q a] ]

-- | The non-blank part of the tape, read from left to right.
output :: Eq a => Config q a -> [a]
output (Config _ (Tape b l r)) = reverse (trim (reverse (trim (reverse l ++ r))))
  where trim = dropWhile (== b)

-- | Show a configuration as @state: tape@.  The tape covers positions
-- @lo..hi@ and the head cell is marked with brackets.
renderConfig :: (q -> String) -> (a -> String) -> Int -> Int -> Config q a -> String
renderConfig shQ shA lo hi (Config q t) =
  shQ q ++ ": " ++ concat [ mark i (shA (cell i t)) | i <- [lo .. hi] ]
  where mark 0 s = "[" ++ s ++ "]"
        mark _ s = s

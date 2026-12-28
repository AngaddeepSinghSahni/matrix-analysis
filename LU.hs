module LU where

import RowReduction
import MatrixOps

-- PA = LU
data LU = LU
  { luP :: Matrix   -- the row swaps
  , luL :: Matrix   -- lower triangular
  , luU :: Matrix   -- upper triangular (the REF)
  } deriving (Show, Eq)

-- The step that cancels out the given step.
undo :: Step -> Step
undo (Swap i j)            = Swap i j
undo (Scale k i)           = Scale (1/k) i
undo (AddScaled k src dst) = AddScaled (-k) src dst

lu :: Matrix -> LU
lu a = LU { luP = p, luL = l, luU = u }
  where
    start      = identity (length a)
    (_, steps) = ref a

    -- P: do only the swaps to the identity.
    swaps = [ Swap i j | Swap i j <- steps ]
    p     = foldl (flip applyStep) start swaps

    -- U: the REF of PA, which doesn't need any swaps.
    (u, stepsPA) = ref (mulM p a)

    -- L: undo every step, last one first, starting from the identity.
    l = foldr (\step m -> applyStep (undo step) m) start stepsPA

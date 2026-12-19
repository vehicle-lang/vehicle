-- Quantifiers over records whose types refer to variables that are bound
-- outside of the quantifier, here `n`. The types of the variables for the
-- fields must still refer to `n` once they are under each other's binders.

record Pair (A : Type) where
  { first  : A
  , second : A
  }

@network
f : Tensor Real [2] -> Tensor Real [1]

bounded : (n : Nat) -> Tensor Real [n] -> Bool
bounded n x = forall i . 0 <= x ! i <= 1

decreasingFor : (n : Nat) -> (Tensor Real [n] -> Tensor Real [2]) -> Bool
decreasingFor n g = forall (q : Pair (Tensor Real [n])) .
  bounded n q.first and bounded n q.second => f (g q.first) ! 0 > f (g q.second) ! 0

@property
p : Bool
p = decreasingFor 2 (\x -> x)

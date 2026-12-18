-- A quantifier in the condition of an `if` in a comparison occurs both
-- positively and negatively once the `if` is lifted out of the comparison.

@network
f : Tensor Real [1] -> Tensor Real [1]

@property
p : Bool
p = exists x . 0 <= x <= 1 and f [x] ! 0 > (if (exists y . 0 <= y <= 1 and f [y] ! 0 > x) then 1 else 0)

-- The functions that `vehicle verify` uses to check the witnesses and
-- counterexamples found by the verifier, which are written to the check
-- program `.vcl-witness-predicates` in the verification cache.

@network
f : Tensor Real [1] -> Tensor Real [1]

type Input = Tensor Real [1]

offset : Real
offset = 2

inRange : Real -> Bool
inRange v = 0 <= v <= 1

score : Input -> Real
score x = f x ! 0 + offset

@tensor
record Point where
  { px : Real
  , py : Real
  }

-- A counterexample is checked using the declarations the property uses.
@property
helpers : Bool
helpers = forall (x : Input) . inRange (x ! 0) => score x >= 0

-- A variable whose type is a record is checked using its tensor representation.
@property
recordVar : Bool
recordVar = exists (p : Point) . inRange p.px and inRange p.py and f [p.px] ! 0 > f [p.py] ! 0

-- Nested quantifiers become a single function of all of their variables.
@property
nested : Bool
nested = exists x . exists y . inRange x and inRange y and f [x] ! 0 > f [y] ! 0

-- Each query set in a property has its own witness predicate.
@property
severalQuerySets : Bool
severalQuerySets = (forall x . inRange x => f [x] ! 0 >= 0) or (exists x . inRange x and f [x] ! 0 > 1)

-- Each property in a multi-property has its own witness predicates.
@property
multi : Vector Bool 2
multi = foreach i . forall x . inRange x => f [x] ! 0 >= (if i == 0 then 0 else 1)

-- A quantifier that normalisation discards, here in a branch of an `if` that
-- is not taken, does not appear in the witness predicate.
@property
discardedQuantifier : Bool
discardedQuantifier = exists x . inRange x and f [x] ! 0 > 0 and (if 1 > 0 then True else (exists y . inRange y and f [y] ! 0 > 1))

chooseOrSearch : Bool -> Bool
chooseOrSearch b = if b then True else (exists y . inRange y and f [y] ! 0 > 1)

-- The same holds for a quantifier in a declaration that the property uses.
@property
discardedQuantifierInDeclaration : Bool
discardedQuantifierInDeclaration = exists x . inRange x and f [x] ! 0 > 0 and chooseOrSearch True

thresholdOrSearch : Bool -> Real
thresholdOrSearch b = if b then 0 else (if (exists y . inRange y and f [y] ! 0 > 1) then 1 else 2)

-- The same holds for a quantifier in an argument of a comparison.
@property
discardedQuantifierInComparison : Bool
discardedQuantifierInComparison = exists x . inRange x and f [x] ! 0 > thresholdOrSearch True

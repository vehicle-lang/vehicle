enum Colour = Red | Green | Blue

score : Colour -> Real
score c = case c of
  Red -> 1
  Green -> 2
  Blue -> 3

isRed : Colour -> Bool
isRed c = case c of
  Red -> True
  _ -> False

fromBool : Bool -> Index 3
fromBool b = case b of { True -> 1 ; False -> 2 }

fromIdx : Index 3 -> Colour
fromIdx i = case i of
  0 -> Red
  1 -> Green
  _ -> Blue

nested : Colour -> Bool -> Real
nested c b = case c of
  Red -> case b of
    True -> 1
    False -> 2
  _ -> 3 + score c

property p:
  type = Bool
  definition = forall c . score c > 0 and isRed c => nested c True == 1

inline : Bool -> Real
inline b = 1 + (case b of True -> 1 ; False -> 2)

-- Case expressions are evaluated when their scrutinee is a constructor, both
-- in other declarations (once their patterns have been checked) and within
-- their own declaration (before then).
size : Colour -> Nat
size c = case c of
  Red -> 1
  Blue -> 3
  _ -> 2

sizedByGreen : Vector Real (size Green)
sizedByGreen = [1, 2]

sizedByBool : Vector Real (case False of { True -> 2 ; False -> 3 })
sizedByBool = [1, 2, 3]

sizedByIndex : Vector Real (case (1 : Index 3) of { 0 -> 4 ; _ -> 1 })
sizedByIndex = [1]

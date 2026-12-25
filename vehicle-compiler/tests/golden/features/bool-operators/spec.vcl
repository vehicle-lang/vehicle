-- Boolean operators

andBool : Bool -> Bool -> Bool
andBool x y = x and y

orBool : Bool -> Bool -> Bool
orBool x y = x or y

notBool : Bool -> Bool
notBool x = not x

impliesBool : Bool -> Bool -> Bool
impliesBool x y = x => y

mixed : Bool -> Bool -> Bool -> Bool
mixed x y z = not (x and y) or (not z => x)

property prop:
  type = Bool
  definition = forall (x : Bool) . x or not x

precedence : Bool -> Bool -> Bool -> Bool
precedence x y z = (x and y) => (y or z)

precedenceNested : Bool -> Bool -> Bool -> Bool
precedenceNested x y z = (x => y) => z

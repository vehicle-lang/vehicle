-- Booleans whose type is fixed to be decidable (e.g. record fields) being used
-- where a proposition is required, which in the ITP backends requires them to
-- be coerced to propositions.

@network
f : Tensor Real [1] -> Tensor Real [1]

record Inner where
  { flag : Bool
  , val  : Real
  }

-- A Bool record field used as a proposition.
asProp : Inner -> Bool
asProp o = o.flag and (forall x . f x ! 0 >= o.val)

-- A Bool record field used as a decidable Boolean, which is not coerced.
asBool : Inner -> Bool
asBool o = if o.flag then o.val > 0 else o.val < 0

@property
fields : Bool
fields = asProp { flag = True, val = 1 } and asBool { flag = False, val = 2 }

-- A function returning a Bool record field, used as a proposition.
getFlag : Inner -> Bool
getFlag o = o.flag

@property
viaFunction : Bool
viaFunction = forall (x : Real) . getFlag { flag = x > 0, val = x } or x <= 0

-- Boolean literals used as propositions.
@property
literals : Bool
literals = True and (False or (forall x . f x ! 0 >= 0))

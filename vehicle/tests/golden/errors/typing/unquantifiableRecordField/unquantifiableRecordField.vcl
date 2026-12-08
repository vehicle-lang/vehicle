-- A record can only be quantified over if all of its fields can be.

record Inner where
  { flag : Bool
  , val  : Real
  }

record Outer where
  { inner : Inner
  , i     : Index 3
  }

@property
p : Bool
p = exists (o : Outer) . o.inner.val > 0

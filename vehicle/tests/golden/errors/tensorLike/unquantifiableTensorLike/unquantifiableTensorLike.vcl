-- A `@tensor` record can only be quantified over if its fields can be.

@tensor
record Flags where
  { a : Bool
  , b : Bool
  }

@property
p : Bool
p = forall (q : Flags) . q.a or not q.a

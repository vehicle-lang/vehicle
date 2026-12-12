-- A `@tensor` record can only be quantified over if its fields can be.

@tensor
record Flags where
  { a : Tensor Bool [2]
  , b : Tensor Bool [2]
  }

@property
p : Bool
p = forall (q : Flags) . q.a ! 0 or not q.b ! 1

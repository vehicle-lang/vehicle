-- Quantification over a (nested) record with a field of type `Bool`.

@network
f : Tensor Real [1] -> Tensor Real [1]

record Inner where
  { flag : Bool
  , val  : Real
  }

record Outer where
  { inner : Inner
  }

@property
p : Bool
p = forall (o : Outer) . -1 <= o.inner.val <= 1 =>
  (if o.inner.flag then f [o.inner.val] ! 0 >= 0 else f [o.inner.val] ! 0 <= 0)

@property
q : Bool
q = exists (o : Outer) . -1 <= o.inner.val <= 1 and o.inner.flag and f [o.inner.val] ! 0 >= 0

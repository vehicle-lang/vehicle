-- Quantification over a (nested) record with a field of type `Bool`.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

record Inner:
  flag : Bool
  val  : Real

record Outer:
  inner : Inner

property p:
  type = Bool
  definition = forall (o : Outer) . -1 <= o.inner.val <= 1 =>
    (if o.inner.flag then f [o.inner.val] ! 0 >= 0 else f [o.inner.val] ! 0 <= 0)

property q:
  type = Bool
  definition = exists (o : Outer) . -1 <= o.inner.val <= 1 and o.inner.flag and f [o.inner.val] ! 0 >= 0

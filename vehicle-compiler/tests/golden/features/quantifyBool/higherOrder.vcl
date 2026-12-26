-- Quantification over `Bool` inside a higher-order function.

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

everyBool : (Bool -> Bool) -> Bool
everyBool h = forall (b : Bool) . h b

property higherOrder:
  type = Bool
  definition = everyBool (\c -> c or (forall x . -1 <= x ! 0 <= 1 => f x ! 0 >= 0))

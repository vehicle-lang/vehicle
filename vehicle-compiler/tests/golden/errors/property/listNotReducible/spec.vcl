network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

-- The number of elements depends on the output of the network.
property p:
  type = List Bool
  definition = if f [0] ! 0 >= 0 then [f [1] ! 0 >= 0] else []

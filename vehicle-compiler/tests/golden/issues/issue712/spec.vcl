network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

decide : Tensor Real [1] -> Index 2
decide x = if f x ! 0 < 0.5 then 0 else 1

property isMalicious:
  type = Bool
  definition = decide [0] == 1

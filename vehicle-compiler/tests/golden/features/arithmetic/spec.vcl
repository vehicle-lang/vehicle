precedence : Real -> Real -> Real -> Real
precedence x y z = x + 2 * y - z / y

natLitNatLitDiv : Real
natLitNatLitDiv = 1 / 2

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

property property:
  type = Bool
  definition = f [natLitNatLitDiv] ! 0 >= 0

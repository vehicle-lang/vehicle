network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

-- With `f` the identity, `f [1] ! 0 >= 3` is violated by 2.
property andF:
  type = Bool
  definition = f [1] ! 0 >= 3 and 5 <= 1.5
property andT:
  type = Bool
  definition = 0.5 <= 3 and f [1] ! 0 >= 3
property orF:
  type = Bool
  definition = f [1] ! 0 >= 3 or 5 <= 1.5
property orT:
  type = Bool
  definition = 0.5 <= 3 or f [1] ! 0 >= 3
property impFL:
  type = Bool
  definition = 5 <= 1.5 => f [1] ! 0 >= 3
property impTL:
  type = Bool
  definition = 0.5 <= 3 => f [1] ! 0 >= 3
property impLF:
  type = Bool
  definition = f [1] ! 0 >= 3 => 5 <= 1.5
property impLT:
  type = Bool
  definition = f [1] ! 0 >= 3 => 0.5 <= 3

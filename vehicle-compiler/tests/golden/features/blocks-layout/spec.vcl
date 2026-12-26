-- The different ways in which blocks can be laid out.

-- On a single line.
parameter a: type = Real

-- With comments, blank lines and deeper indentation.
parameter b:

      -- The type
      type = Real

      inferable = False  -- This is the default

-- Values can be continued on the following lines if they are indented further.
network f:
  batchDimensions =
    1
  input x:
    type =
      Tensor
        Real [2]

  output y: type = Tensor Real [1]

-- Records may have no fields.
record Empty:

record Point:
  first  : Real
  second :
    Real

-- Brackets can be closed at any level of indentation.
origin : Point
origin = {
  first = 0,
  second = 0
}

-- The type of a property can be omitted, and the options given in any order.
property p:
  definition = forall x .
    let y = f x in
      a <= x ! 0 <= b =>
        y ! 0 >= origin.first and
        case True of
          True -> y ! 0 >= 0
          False -> False

property q:
  definition = f [0, 0] ! 0 >= 0
  type = Bool

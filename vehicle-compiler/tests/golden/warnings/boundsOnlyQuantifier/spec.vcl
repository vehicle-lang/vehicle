property prop1:
  type = Bool
  definition = exists (x : Real) . 0 <= x <= 1

property prop2:
  type = Bool
  definition = exists (x : Real) . (0 <= x <= 1) or (0.5 <= x <= 1.5)

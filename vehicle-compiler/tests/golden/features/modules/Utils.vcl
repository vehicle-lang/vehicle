import Shapes.Box

network f:
  input x:
    type = Real
  output y:
    type = Real

clamp : Real -> Real
clamp x = min upper (max lower x)

-- Properties in imported modules are not compiled.
property lowerBelowUpper:
  type = Bool
  definition = lower <= upper

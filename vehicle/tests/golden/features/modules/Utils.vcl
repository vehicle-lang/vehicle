import Shapes.Box

@network
f : Real -> Real

clamp : Real -> Real
clamp x = min upper (max lower x)

-- Properties in imported modules are not compiled.
@property
lowerBelowUpper : Bool
lowerBelowUpper = lower <= upper

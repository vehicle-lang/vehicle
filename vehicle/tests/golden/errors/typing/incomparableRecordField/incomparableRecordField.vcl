-- Records can only be compared if all of their fields can be.

record Inner where
  { flag : Bool
  , val  : Real
  }

f : Inner -> Inner -> Bool
f b c = b == c

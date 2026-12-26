-- Records can only be compared if all of their fields can be.

record Inner:
  flag : Bool
  val  : Real

f : Inner -> Inner -> Bool
f b c = b == c

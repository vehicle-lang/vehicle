enum Colour = Red | Green | Blue

myRed : Colour
myRed = Red

f : Colour -> Real
f c = case c of
  myRed -> 1
  _ -> 2

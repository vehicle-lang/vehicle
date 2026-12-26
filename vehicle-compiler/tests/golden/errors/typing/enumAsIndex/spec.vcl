enum Colour = Red | Green

f : Index 2 -> Bool
f i = i == 0

property p:
  type = Bool
  definition = f Red

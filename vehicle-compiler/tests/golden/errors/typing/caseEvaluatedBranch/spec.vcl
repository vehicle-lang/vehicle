enum Colour = Red | Green | Blue

size : Colour -> Nat
size c = case c of
  Red -> 1
  _ -> 2

v : Vector Real (size Red)
v = [1, 2]

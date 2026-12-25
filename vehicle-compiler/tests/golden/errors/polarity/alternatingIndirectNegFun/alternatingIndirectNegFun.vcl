network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

myForall : Real -> Bool
myForall y = forall x . f x ! 0 >= y

notApp : (Real -> Bool) -> Real -> Bool
notApp (f : Real -> Bool) x = not (f x)

property p:
  type = Bool
  definition = forall y . notApp myForall y

encodeNat : Nat -> Real
encodeNat n = 0

network f:
  input x:
    type = Nat
    encoding = encodeNat
  output y:
    type = Real

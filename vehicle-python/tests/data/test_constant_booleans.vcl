@network
f : Tensor Real [1] -> Tensor Real [1]

-- With `f` the identity, `f [1] ! 0 >= 3` is violated by 2.
@property
andF : Bool
andF = f [1] ! 0 >= 3 and 5 <= 1.5
@property
andT : Bool
andT = 0.5 <= 3 and f [1] ! 0 >= 3
@property
orF : Bool
orF = f [1] ! 0 >= 3 or 5 <= 1.5
@property
orT : Bool
orT = 0.5 <= 3 or f [1] ! 0 >= 3
@property
impFL : Bool
impFL = 5 <= 1.5 => f [1] ! 0 >= 3
@property
impTL : Bool
impTL = 0.5 <= 3 => f [1] ! 0 >= 3
@property
impLF : Bool
impLF = f [1] ! 0 >= 3 => 5 <= 1.5
@property
impLT : Bool
impLT = f [1] ! 0 >= 3 => 0.5 <= 3

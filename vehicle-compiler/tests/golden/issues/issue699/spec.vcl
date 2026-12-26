type Image = Tensor Real [1, 1]

type Label = Index 10

validImage : Image -> Bool
validImage x = forall i j . 0 <= x ! i ! j <= 1

network classifier:
  input x:
    type = Image
  output y:
    type = Tensor Real [10]

scaler : Image -> Real
scaler x = classifier x ! 0 + classifier x ! 1

scaleCOutput : Image -> Label -> Real
scaleCOutput x i = ((classifier x) ! i)  / (scaler x)

advises : Image -> Label -> Bool
advises x i = scaleCOutput x i > 0.5

epsilon : Real
epsilon = 0.5

boundedByEpsilon : Image -> Bool
boundedByEpsilon x = forall i j . -epsilon <= x ! i ! j <= epsilon

robustAround : Image -> Label -> Bool
robustAround image label = forall pertubation .
  let perturbedImage = image - pertubation in
  boundedByEpsilon pertubation and validImage perturbedImage =>
    advises perturbedImage label

property robust:
  type = Bool
  definition = robustAround [[0.5]] 0

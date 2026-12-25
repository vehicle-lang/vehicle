-- As `foreach` is overloaded, the type of the property cannot be inferred.

dataset inputs:
  type = Vector (Tensor Real [2]) 3

property nonNegative:
  definition = foreach i . inputs ! i ! 0 >= 0

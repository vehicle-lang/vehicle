-- The type of each input is checked separately, and the error refers to the
-- input that is not valid.

network f:
  input image:
    type = Tensor Real [2]
  input label:
    type = Index 3
  output y:
    type = Real

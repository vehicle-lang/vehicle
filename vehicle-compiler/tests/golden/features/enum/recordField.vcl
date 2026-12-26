-- Quantification over a record with a field whose type is an enum.

enum Colour = Red | Green | Blue

network f:
  input x:
    type = Tensor Real [1]
  output y:
    type = Tensor Real [1]

record Pixel:
  colour : Colour
  intensity : Real

property p:
  type = Bool
  definition = exists (px : Pixel) . px.colour != Blue and 0 <= px.intensity <= 1 and f [px.intensity] ! 0 >= 0

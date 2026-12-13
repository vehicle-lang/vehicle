-- Quantification over a record with a field whose type is an enum.

enum Colour = Red | Green | Blue

@network
f : Tensor Real [1] -> Tensor Real [1]

record Pixel where
  { colour : Colour
  , intensity : Real
  }

@property
p : Bool
p = exists (px : Pixel) . px.colour != Blue and 0 <= px.intensity <= 1 and f [px.intensity] ! 0 >= 0

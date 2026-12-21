-- Tests that the copy of an imported declaration that is specialised to an
-- instance declared in this module comes after that instance.

import Encodings

enum Colour = Red | Green | Blue

@property
greenIndicator : Bool
greenIndicator = indicator Green == [0, 1, 0]

@property
indicators : Bool
indicators = forall (c : Colour) . indicator c ! 0 <= 1

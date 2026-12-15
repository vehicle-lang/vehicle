import Utils
import Shapes.Box

@property
staysInBox : Bool
staysInBox = forall x . inBox x => inBox (f x)

@property
clampedStaysInBox : Bool
clampedStaysInBox = forall x . inBox x => inBox (clamp (f x))

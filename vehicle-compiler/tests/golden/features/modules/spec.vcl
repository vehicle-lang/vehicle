import Utils
import Shapes.Box

property staysInBox:
  type = Bool
  definition = forall x . inBox x => inBox (f x)

property clampedStaysInBox:
  type = Bool
  definition = forall x . inBox x => inBox (clamp (f x))

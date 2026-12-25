-- Polymorphic declarations that are not used by any declaration being compiled
-- can't be specialised, and so are omitted with a warning.

f : Index n -> Bool
f i = True

g : Index n -> Bool
g i = f i

property p:
  type = Bool
  definition = True

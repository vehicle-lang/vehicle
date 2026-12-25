-- Tests quantifiers over tensor records whose fields are tensors of a
-- finite type. They are quantified over as their underlying tensor.

tensor record Flags:
  a : Tensor Bool [2]
  b : Tensor Bool [2]

property flags:
  type = Bool
  definition = forall (q : Flags) . q.a ! 0 or not q.b ! 1

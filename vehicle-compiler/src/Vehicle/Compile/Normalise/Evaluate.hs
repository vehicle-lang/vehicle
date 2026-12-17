-- | Evaluation of builtins, i.e. what each builtin computes when applied to
-- arguments that are canonical (e.g. literals, stacks and constant tensors).
-- See `Vehicle.Compile.Normalise.Simplify` for rewriting expressions whose
-- arguments are not canonical.
--
-- Each `evalX` function performs a single step of evaluation and relies on
-- `force` to reduce its arguments. During type-checking `force` evaluates builtins,
-- but after type-checking it does not (see `TypedEvalScheme`), in which case it is
-- up to the caller to have already reduced the arguments.
module Vehicle.Compile.Normalise.Evaluate
  ( module X,
  )
where

import Vehicle.Compile.Normalise.Evaluate.Bool as X
import Vehicle.Compile.Normalise.Evaluate.Core as X
import Vehicle.Compile.Normalise.Evaluate.List as X
import Vehicle.Compile.Normalise.Evaluate.Nat as X
import Vehicle.Compile.Normalise.Evaluate.Rat as X
import Vehicle.Compile.Normalise.Evaluate.Tensor as X
import Vehicle.Compile.Normalise.Evaluate.Vector as X

-- Okay so the important thing to remember about this module is that we have
-- a variety of different typing schemes for builtins (standard, polarity,
-- linearity etc.). Normalisation needs to work for all of these, and
-- therefore we can't guarantee what the implicit and instance arguments are
-- going to be for a given builtin. However, explicit arguments are always
-- the same in every type system.

-- Therefore this can be viewed as a type of runtime irrelevance, where only
-- the explicit arguments are runtime relevant. This notion isn't made
-- explicit in the code below. Maybe there's a nice way of doing so?

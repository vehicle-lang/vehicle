-- | The contents of the queries that are passed to the solver.
module Vehicle.Verify.Query where

import Data.List.NonEmpty (NonEmpty)
import Vehicle.Compile.Prelude (InputOrOutput, Name)
import Vehicle.Data.Bound (BoundedValue, Domain)
import Vehicle.Data.Tensor (TensorIndices, TensorShape)
import Vehicle.Verify.Core

-- | The element of an input or output of a network that a query variable
-- represents.
data QueryVariableInfo = QueryVariableInfo
  { -- | Name of the network this query variable belongs to
    networkName :: Name,
    -- | The index of the the network application this variable belongs to
    networkAppIndex :: Int,
    -- | Does the variable represent an input or output tensor
    inputOrOutput :: InputOrOutput,
    -- | If the network is multi-modal, the name of the field of the input or
    -- output record that the tensor represents.
    ioFieldName :: Maybe Name,
    -- | The shape of the tensor
    parentVariableShape :: TensorShape,
    -- | The indices into the tensor to get the element of the tensor.
    parentVariableIndices :: TensorIndices
  }

-- A single assertion for a query.
data QueryAssertion variable = QueryAssertion
  { lhs :: !(NonEmpty (Rational, variable)),
    rel :: !QueryRelation,
    rhs :: !Rational
  }

-- Bounds on query variables, grouped by the network they belong to.
type QueryVariableBounds = [BoundedValue QueryVariable (Domain Rational)]

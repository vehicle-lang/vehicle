from typing_extensions import TypeVar

################################################################################
# Runtime Interface Types (Matching Vehicle Type System)
################################################################################
#
# This file defines the abstract runtime interface that matches the Vehicle type system.
# The Vehicle type system has:
#   - Scalar types: Rat, Index
#   - Tensor type: Tensor a (generic over element type)
#
# Backends provide concrete implementations:
#   - TensorFlow: Tensor → tf.Tensor
#
################################################################################

# Runtime types (matching Vehicle's type system exactly)

# Scalar types (Vehicle's base types)
Index = TypeVar("Index")  # Vehicle Index → backend scalar
Rat = TypeVar("Rat")  # Vehicle Rat → backend scalar
Vector = TypeVar("Vector")  # Vehicle Vector a → backend vector

# Generic tensor type (Vehicle's Tensor a - polymorphic over element type)
Tensor = TypeVar("Tensor")  # Vehicle Tensor a → backend tensor

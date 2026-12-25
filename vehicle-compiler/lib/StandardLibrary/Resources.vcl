-- Property types
typeclass record HasValidPropertyType (t : Type):

@instance
boolTensorHasValidPropertyType : HasValidPropertyType (Tensor Bool dims)
boolTensorHasValidPropertyType = {}

@instance
vectorHasValidPropertyType : {{HasValidPropertyType t}} -> HasValidPropertyType (Vector t dim)
vectorHasValidPropertyType = {}

-- Parameter types
typeclass record HasValidInferableParameterType (t : Type):

@instance
natHasValidInferableParameterType : HasValidInferableParameterType Nat
natHasValidInferableParameterType = {}

typeclass record HasValidNonInferableParameterType (t : Type):

@instance
boolHasValidNonInferableParameterType : HasValidNonInferableParameterType Bool
boolHasValidNonInferableParameterType = {}

@instance
indexHasValidNonInferableParameterType : HasValidNonInferableParameterType (Index n)
indexHasValidNonInferableParameterType = {}

@instance
natHasValidNonInferableParameterType : HasValidNonInferableParameterType Nat
natHasValidNonInferableParameterType = {}

@instance
realHasValidNonInferableParameterType : HasValidNonInferableParameterType Real
realHasValidNonInferableParameterType = {}

-- Tensor-like record types
typeclass record HasValidTensorLikeType (t : Type):

@instance
tensorHasValidTensorLikeType : HasValidTensorLikeType (NonCastingTensor t dims)
tensorHasValidTensorLikeType = {}

-- Network IO
typeclass record HasValidNetworkIOType (t : Type):

@instance
realTensorHasValidNetworkIOType : HasValidNetworkIOType (Tensor Real dims)
realTensorHasValidNetworkIOType = {}

-- Network Fields
typeclass record HasValidNetworkFieldType (t : Type):

@instance
realTensorHasValidNetworkFieldType : HasValidNetworkFieldType (Tensor Real dims)
realTensorHasValidNetworkFieldType = {}

-- Network types
typeclass record HasValidNetworkType (t : Type):

@instance
tensorToTensorHasValidNetworkType : {{ HasValidNetworkIOType t1 }} -> {{ HasValidNetworkIOType t2 }} -> HasValidNetworkType ( t1 -> t2 )
tensorToTensorHasValidNetworkType = {}

-- Dataset tensor element types
typeclass record HasValidDatasetTensorElementType (t : Type):

@instance
natHasValidDatasetTensorElementType : HasValidDatasetTensorElementType Nat
natHasValidDatasetTensorElementType = {}

@instance(default=0)
realHasValidDatasetTensorElementType : HasValidDatasetTensorElementType NonCastingReal
realHasValidDatasetTensorElementType = {}

@instance
indexHasValidDatasetTensorElementType : HasValidDatasetTensorElementType (NonCastingIndex n)
indexHasValidDatasetTensorElementType = {}

-- Dataset list element types
typeclass record HasValidDatasetListElementType (t : Type):

@instance
listHasValidDatasetListElementType : {{HasValidDatasetListElementType t}} -> HasValidDatasetListElementType (List t)
listHasValidDatasetListElementType = {}

@instance
vectorHasValidDatasetListElementType : {{HasValidDatasetListElementType t}} -> HasValidDatasetListElementType (Vector t dim)
vectorHasValidDatasetListElementType = {}

@instance
tensorHasValidDatasetListElementType : {{HasValidDatasetTensorElementType t}} -> HasValidDatasetListElementType (NonCastingTensor t dims)
tensorHasValidDatasetListElementType = {}

@instance
natHasValidDatasetListElementType : HasValidDatasetListElementType Nat
natHasValidDatasetListElementType = {}

-- Dataset types
typeclass record HasValidDatasetType (t : Type):

@instance
listHasValidDatasetType : {{HasValidDatasetListElementType t}} -> HasValidDatasetType (List t)
listHasValidDatasetType = {}

@instance
vectorHasValidDatasetType : {{HasValidDatasetListElementType t}} -> HasValidDatasetType (Vector t dim)
vectorHasValidDatasetType = {}

@instance
tensorHasValidDatasetType : {{HasValidDatasetTensorElementType t}} -> HasValidDatasetType (NonCastingTensor t dims)
tensorHasValidDatasetType = {}

{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.Print
  ( supportedNetworkTypes,
  )
where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as Text
import Vehicle.Compile.Type.Core (RestrictedDecl (..))
import Vehicle.Data.AST.Expr.Scoped (CheckingExpr, GenericExpr (..), normAppList, pattern App)
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.Interface (pattern ICons, pattern IDimNil, pattern IListType, pattern INatLiteral, pattern INatType, pattern IRatType, pattern ITensorType, pattern IVectorType)
import Vehicle.Libraries.Stdlib (hasQuantifierIdent, isFiniteIdent, validNetworkFieldTypeIdent, validNetworkIOTypeIdent, validNetworkTypeIdent)
import Vehicle.Prelude

instance PrintableBuiltin Builtin where
  coercionArgs b = case b of
    BuiltinCast FromNat {} -> Just $ \args -> argExpr $ last args
    BuiltinCast FromRat {} -> Just $ \args -> argExpr $ last args
    TypeClassOp FromNatTC {} -> Just $ \args -> argExpr $ last args
    TypeClassOp FromRatTC {} -> Just $ \args -> argExpr $ last args
    TypeClassOp VecLiteralTC {} -> Just $ \args -> normAppList (Builtin mempty b) args
    _ -> Nothing

  explainInstanceFailure = explainStandardInstanceFailure

  explainTypeRestrictionFailure = explainStandardTypeRestrictionFailure

explainStandardInstanceFailure :: forall a. InstanceFailure Builtin a -> Maybe (InstanceFailureExplanation a)
explainStandardInstanceFailure InstanceFailure {..} = case (failedTypeClass, explicitArgExprs failedTypeClassArgs) of
  -- A number literal used where a vector or tensor is expected.
  (Right (TypeClass tc), [expectedType])
    | isNumberLiteralClass tc,
      Just container <- containerDescription expectedType ->
        problem $
          failedOpDoc
            <+> "is a single number, but it is used where"
            <+> container
            <+> "of type"
            <+> squotes (prettyExpr expectedType)
            <+> "is expected."
  -- A vector literal with the wrong number of elements.
  (Right (TypeClass HasVecLits), [expectedType, _elemType, INatLiteral actualLength])
    | Just expectedLength <- expectedVectorLength expectedType,
      expectedLength /= actualLength ->
        problem $
          failedOpDoc
            <+> "has"
            <+> numberOf actualLength "element"
            <> ", but its expected type"
              <+> squotes (prettyExpr expectedType)
              <+> "requires"
              <+> pretty expectedLength
            <> "."
  -- A vector literal whose elements have the wrong type.
  (Right (TypeClass HasVecLits), [expectedType, actualElemType, _length])
    | Just requiredElemType <- requiredElementType expectedType,
      isKnown actualElemType,
      requiredElemType /= actualElemType ->
        problem $
          failedOpDoc
            <+> "has elements of type"
            <+> squotes (prettyExpr actualElemType)
            <> ", but its expected type"
              <+> squotes (prettyExpr expectedType)
              <+> "requires elements of type"
              <+> squotes (prettyExpr requiredElemType)
            <> "."
  -- A tensor whose elements have an unsupported type. The instances place no
  -- restrictions on the dimensions, so the element type must be the cause.
  (Right (TypeClass IsTensorType), [elemType, _dims]) ->
    problem $
      "Tensors cannot have elements of type"
        <+> squotes (prettyExpr elemType)
        <> "."
        <> line
        <> "The elements of a tensor must have one of the following types:"
        <> line
        <> indent 2 (vsep (["1. Real", "2. Bool", "3. Index n", "4. an enum"] :: [Doc a]))
  -- A quantifier over a variable whose type cannot be quantified over. This
  -- is explained in terms of the variable rather than the quantifier, as that
  -- is how the user thinks of it, and so is reported at the variable.
  (Left tc, [failedType])
    | tc == hasQuantifierIdent,
      Just binder <- failedOpBinder,
      Just variableName <- nameOf binder,
      Just (reason, unquantifiable) <- unquantifiableReason variableName failedType ->
        Just $
          InstanceFailureExplanation
            { explanationProvenance = Just $ provenanceOf binder,
              explanationProblem =
                "Cannot quantify over"
                  <+> squotes (pretty variableName)
                  <+> reason
                  <> "."
                  <> line
                  <> "You may only quantify over variables of the following types:"
                  <> line
                  <> indent 2 quantifiableTypes,
              explanationFix = suggestQuantifiableType unquantifiable failedType
            }
  -- A case expression whose scrutinee is not of a finite type.
  (Left tc, failedType : _)
    | tc == isFiniteIdent,
      isKnown failedType ->
        problem $
          failedOpDoc
            <+> "cannot be used on a value of type"
            <+> squotes (prettyExpr failedType)
            <+> "as it is not a finite type."
            <> line
            <> "Only values of the following types can be matched by a 'case':"
            <> line
            <> indent 2 (vsep (["1. Bool", "2. Index n, where n is a constant", "3. an enum"] :: [Doc a]))
  _ -> Nothing
  where
    prettyExpr = prettyFailureExpr

    problem :: Doc a -> Maybe (InstanceFailureExplanation a)
    problem doc = Just $ InstanceFailureExplanation Nothing doc Nothing

    -- Why the variable cannot be quantified over, along with the part of the
    -- variable that cannot be quantified over (either the variable itself or
    -- one of its fields).
    unquantifiableReason :: Name -> CheckingExpr Builtin -> Maybe (Doc a, Doc a)
    unquantifiableReason variableName failedType = case failedRecordField of
      Nothing ->
        Just
          ( "because it has type" <+> squotes (prettyExpr failedType),
            squotes (pretty variableName)
          )
      Just (originalArgs, fieldPath) -> case explicitArgExprs originalArgs of
        [variableType] -> do
          let fieldPathDoc = pretty (Text.intercalate "." (NonEmpty.toList fieldPath))
          Just
            ( "of type"
                <+> squotes (prettyExpr variableType)
                <+> "because its field"
                <+> squotes fieldPathDoc
                <+> "has type"
                <+> squotes (prettyExpr failedType),
              squotes (pretty variableName <> "." <> fieldPathDoc)
            )
        _ -> Nothing

    quantifiableTypes :: Doc a
    quantifiableTypes =
      vsep
        ( [ "1. Real, or a tensor of Reals (e.g. 'Tensor Real [2, 3]')",
            "2. Bool, Index n or an enum, or a tensor of one of them (e.g. 'Tensor Bool [2]')",
            "3. a record whose fields all have one of these types",
            "4. a tensor of '@tensor' records whose fields all have one of these types"
          ] ::
            [Doc a]
        )

    -- A suggestion of how to fix a quantifier over a variable (or a field of a
    -- variable) whose type cannot be quantified over, if there is one.
    suggestQuantifiableType :: Doc a -> CheckingExpr Builtin -> Maybe (Doc a)
    suggestQuantifiableType var = \case
      INatType ->
        Just $
          "if"
            <+> var
            <+> "can only take a bounded number of values, change its type to 'Index k',"
            <+> "whose values are 0, 1, ..., k - 1."
      IVectorType (ITensorType IRatType IDimNil) n ->
        Just $
          "change its type to"
            <+> squotes ("Tensor Real [" <> prettyExpr n <> "]")
            <> "."
      IListType (ITensorType IRatType IDimNil) ->
        Just $
          "if"
            <+> var
            <+> "always has the same length 'n', change its type to 'Tensor Real [n]'."
      _ -> Nothing

    containerDescription :: CheckingExpr Builtin -> Maybe (Doc a)
    containerDescription = \case
      IVectorType {} -> Just "a vector"
      ITensorType _ ICons {} -> Just "a tensor"
      _ -> Nothing

    -- The number of elements that a vector literal must have to have the
    -- type, if it is known.
    expectedVectorLength :: CheckingExpr Builtin -> Maybe Int
    expectedVectorLength = \case
      IVectorType _ (INatLiteral n) -> Just n
      ITensorType _ (ICons _ (INatLiteral n) _) -> Just n
      _ -> Nothing

    -- The type that the elements of a vector literal must have to have the
    -- type, if it is known.
    requiredElementType :: CheckingExpr Builtin -> Maybe (CheckingExpr Builtin)
    requiredElementType = \case
      IVectorType tElem _ -> Just tElem
      ITensorType tElem (ICons _ _ dims) -> Just (ITensorType tElem dims)
      _ -> Nothing

    -- Whether the type has been worked out, i.e. is not an unsolved
    -- meta-variable.
    isKnown :: CheckingExpr Builtin -> Bool
    isKnown = \case
      Meta {} -> False
      App (Meta {}) _ -> False
      _ -> True

    isNumberLiteralClass :: TypeClass -> Bool
    isNumberLiteralClass = \case
      HasNatLits -> True
      HasRatLits -> True
      _ -> False

--------------------------------------------------------------------------------
-- Type restrictions

explainStandardTypeRestrictionFailure :: forall a. TypeRestrictionFailure Builtin a -> Maybe (InstanceFailureExplanation a)
explainStandardTypeRestrictionFailure TypeRestrictionFailure {..} =
  case (restrictionFailedTypeClass, explicitArgExprs restrictionFailedTypeClassArgs) of
    -- The network is not a function.
    (Left tc, [_])
      | tc == validNetworkTypeIdent ->
          Just $ case restrictedType of
            Pi _ binder _
              | visibilityOf binder /= Explicit ->
                  networkExplanation
                    "Networks cannot have implicit or instance arguments."
                    ( Just $ case nameOf binder of
                        Just name ->
                          "if"
                            <+> squotes (pretty name)
                            <+> "is the size of a dimension of the network, then declare it as a parameter instead, e.g."
                            <+> squotes ("@parameter(infer=True)" <+> pretty name <+> ": Nat")
                            <> "."
                        Nothing -> "remove the argument."
                    )
            _ ->
              networkExplanation
                "A network must be a function from its input to its output."
                (Just "change the type to a function, e.g. 'Tensor Real [2] -> Tensor Real [1]'.")
    -- The input or output of the network is not valid.
    (Left tc, [failedType])
      | tc == validNetworkIOTypeIdent,
        Pi _ inputBinder _ <- restrictedType -> do
          let io = if typeOf inputBinder == failedType then "input" else "output"
          Just $ case failedType of
            -- The network has more than one argument, and so its output is a
            -- function.
            Pi {} -> networkExplanation (multipleInputs failedType) (Just multipleInputsFix)
            _ ->
              networkExplanation
                ( "The"
                    <+> io
                    <+> "of"
                    <+> networkDoc
                    <+> "has type"
                    <+> squotes (prettyExpr failedType)
                    <> invalidTensorReason failedType
                    <> "."
                )
                (invalidTensorFix failedType)
    -- A field of a record that is the input or output of the network is not
    -- valid.
    (Left tc, [failedType])
      | tc == validNetworkFieldTypeIdent,
        Just (recordIdent, fieldPath) <- restrictionFailedRecordField ->
          Just $
            networkExplanation
              ( recordDescription recordIdent
                  <+> "field"
                  <+> squotes (prettyFieldPath fieldPath)
                  <+> "has type"
                  <+> squotes (prettyExpr failedType)
                  <> invalidTensorReason failedType
                  <> "."
              )
              (invalidTensorFix failedType)
    _ -> Nothing
  where
    prettyExpr = prettyRestrictionExpr

    networkDoc :: Doc a
    networkDoc = pretty RestrictedNetwork <+> squotes (pretty (nameOf restrictedIdent :: Name))

    networkExplanation :: Doc a -> Maybe (Doc a) -> InstanceFailureExplanation a
    networkExplanation reason fix =
      InstanceFailureExplanation
        { explanationProvenance = Nothing,
          explanationProblem =
            "The type of"
              <+> networkDoc
              <> ":"
              <> line
              <> indent 2 (prettyExpr restrictedType)
              <> line
              <> "is not supported."
                <+> reason
              <> line
              <> supportedNetworkTypes,
          explanationFix = fix
        }

    multipleInputs :: CheckingExpr Builtin -> Doc a
    multipleInputs outputType =
      "A network must have a single input, but"
        <+> networkDoc
        <+> "takes another input after the first one, as its output would have type"
        <+> squotes (prettyExpr outputType)
        <> "."

    multipleInputsFix :: Doc a
    multipleInputsFix =
      "if the network has several inputs, then declare a record with one field for each of them,"
        <+> "and make the record the type of the input of the network."

    -- Why a type, which is either the input or output of the network, or
    -- one of the fields of a record that is, is not a valid tensor.
    invalidTensorReason :: CheckingExpr Builtin -> Doc a
    invalidTensorReason = \case
      ITensorType tElem IDimNil ->
        ", but networks can only take and return Reals and tensors of Reals, not"
          <+> squotes (prettyExpr tElem)
      ITensorType tElem _ ->
        ", but networks can only take and return tensors of Reals, not tensors of"
          <+> squotes (prettyExpr tElem)
      _ -> ", which is not a tensor of Reals"

    -- A suggestion of how to fix a type that is not a valid tensor.
    invalidTensorFix :: CheckingExpr Builtin -> Maybe (Doc a)
    invalidTensorFix = \case
      IVectorType (ITensorType IRatType IDimNil) n ->
        Just $
          "change the type to"
            <+> squotes ("Tensor Real [" <> prettyExpr n <> "]")
            <> "."
      IListType (ITensorType IRatType IDimNil) ->
        Just "change the type to 'Tensor Real [n]', where 'n' is the length of the list."
      ITensorType {} -> Just encodeAsRealsFix
      INatType -> Just encodeAsRealsFix
      _ -> Nothing

    encodeAsRealsFix :: Doc a
    encodeAsRealsFix =
      "networks only operate on Reals, so encode other values as Reals before passing them to the network"
        <+> "(or decode them afterwards), e.g. a value of an enum with k constructors as a one-hot 'Tensor Real [k]'."

    -- A description of the record whose field is invalid, in terms of whether
    -- it is the input or output of the network.
    recordDescription :: Identifier -> Doc a
    recordDescription recordIdent = case restrictedType of
      Pi _ inputBinder outputType
        | isRecordType recordIdent (typeOf inputBinder) -> ioDescription "input" (typeOf inputBinder)
        | isRecordType recordIdent outputType -> ioDescription "output" outputType
      _ -> "The record" <+> squotes (pretty (nameOf recordIdent :: Name)) <> "'s"
      where
        ioDescription io typ = "The" <+> io <+> "of" <+> networkDoc <+> "has type" <+> squotes (prettyExpr typ) <> ", whose"

    -- Whether the type is the record or a tensor of the record.
    isRecordType :: Identifier -> CheckingExpr Builtin -> Bool
    isRecordType recordIdent = \case
      FreeVar _ ident -> ident == recordIdent
      App (FreeVar _ ident) _ -> ident == recordIdent
      ITensorType (Builtin _ (BuiltinType (TensorRecordType ident))) _ -> ident == recordIdent
      _ -> False

    prettyFieldPath :: NonEmpty Name -> Doc a
    prettyFieldPath path = pretty (Text.intercalate "." (NonEmpty.toList path))

-- | A description of the types that networks may have.
supportedNetworkTypes :: forall a. Doc a
supportedNetworkTypes =
  "A network must have a type of the form 'S -> T', where its input 'S' and its output 'T' are each either:"
    <> line
    <> indent
      2
      ( vsep
          ( [ "1. a tensor of Reals, e.g. 'Real' or 'Tensor Real [2, 3]',",
              "2. a tensor of '@tensor' records whose fields are tensors of Reals, or",
              "3. a record whose fields are of one of the above types, for a network with several inputs or outputs."
            ] ::
              [Doc a]
          )
      )
    <> line
    <> "The dimensions of the tensors must be constants at compile time."

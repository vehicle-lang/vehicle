{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Data.Builtin.Standard.Print () where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as Text
import Vehicle.Data.AST.Expr.Scoped (Arg, Expr (..), normAppList, pattern App)
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Builtin.Standard.Core
import Vehicle.Data.Code.Interface (pattern IBoolType, pattern ICons, pattern IDimNil, pattern IListType, pattern INatLiteral, pattern INatType, pattern IRatType, pattern ITensorType, pattern IVectorType)
import Vehicle.Libraries.Stdlib (hasQuantifierIdent)
import Vehicle.Prelude

instance PrintableBuiltin Builtin where
  coercionArgs b = case b of
    BuiltinCast FromNat {} -> Just $ \args -> argExpr $ last args
    BuiltinCast FromRat {} -> Just $ \args -> argExpr $ last args
    TypeClassOp FromNatTC {} -> Just $ \args -> argExpr $ last args
    TypeClassOp FromRatTC {} -> Just $ \args -> argExpr $ last args
    TypeClassOp VecLiteralTC {} -> Just $ \args -> normAppList (Builtin mempty b) args
    _ -> Nothing

  isDerivedBuiltin b = case b of
    DerivedFunction f -> Just $ identifierOf f
    _ -> Nothing

  explainInstanceFailure = explainStandardInstanceFailure

explainStandardInstanceFailure :: InstanceFailure Builtin a -> Maybe (InstanceFailureExplanation a)
explainStandardInstanceFailure failure@InstanceFailure {..}
  | failedTypeClass == Left hasQuantifierIdent = explainQuantifierFailure failure
  | otherwise = problemOnly <$> explainOtherInstanceFailure prettyFailureExpr failedOpDoc failedTypeClass failedTypeClassArgs
  where
    problemOnly problem = InstanceFailureExplanation Nothing problem Nothing

-- | Explains why a variable cannot be quantified over. Quantifiers are explained
-- in terms of the variable being quantified over, rather than as overloaded
-- functions, as that is how the user thinks of them.
explainQuantifierFailure :: InstanceFailure Builtin a -> Maybe (InstanceFailureExplanation a)
explainQuantifierFailure InstanceFailure {..} = do
  binder <- failedOpBinder
  variableName <- nameOf binder
  [failedType] <- Just $ explicitArgExprs failedTypeClassArgs
  let variableDoc = squotes (pretty variableName)
  (reason, unquantifiable) <- case failedRecordField of
    Nothing ->
      return
        ( "because it has type" <+> squotes (prettyFailureExpr failedType),
          variableDoc
        )
    Just (originalArgs, fieldPath) -> do
      [variableType] <- Just $ explicitArgExprs originalArgs
      let fieldPathDoc = pretty (Text.intercalate "." (NonEmpty.toList fieldPath))
      return
        ( "of type"
            <+> squotes (prettyFailureExpr variableType)
            <+> "because its field"
            <+> squotes fieldPathDoc
            <+> "has type"
            <+> squotes (prettyFailureExpr failedType),
          squotes (pretty variableName <> "." <> fieldPathDoc)
        )
  return $
    InstanceFailureExplanation
      { explanationProvenance = Just $ provenanceOf binder,
        explanationProblem =
          "Cannot quantify over"
            <+> variableDoc
            <+> reason
            <> "."
            <> line
            <> "Vehicle can only quantify over variables of the following types, as these are the only types whose values it knows how to search through:"
            <> line
            <> indent 2 quantifiableTypes,
        explanationFix = suggestQuantifiableType prettyFailureExpr unquantifiable failedType
      }
  where
    quantifiableTypes =
      vsep
        ( [ "1. Real, or a tensor of Reals (e.g. 'Tensor Real [2, 3]')",
            "2. Index n",
            "3. a record whose fields all have one of these types"
          ] ::
            [Doc a]
        )

-- | A suggestion of how to fix a quantifier over a variable (or a field of a
-- variable) whose type cannot be quantified over, if there is one.
suggestQuantifiableType :: (Expr Builtin -> Doc a) -> Doc a -> Expr Builtin -> Maybe (Doc a)
suggestQuantifiableType prettyExpr var = \case
  INatType ->
    Just $
      "if"
        <+> var
        <+> "can only take a bounded number of values, change its type to 'Index k',"
        <+> "whose values are 0, 1, ..., k - 1."
  ITensorType IBoolType IDimNil ->
    Just $
      "write the property separately for the cases where"
        <+> var
        <+> "is 'True' and where it is 'False'."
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

explainOtherInstanceFailure ::
  (Expr Builtin -> Doc a) ->
  Doc a ->
  Either Identifier Builtin ->
  [Arg Builtin] ->
  Maybe (Doc a)
explainOtherInstanceFailure prettyExpr opDoc typeClass args = case (typeClass, explicitArgExprs args) of
  -- A number literal used where a vector or tensor is expected.
  (Right (TypeClass tc), [expectedType])
    | isNumberLiteralClass tc,
      Just container <- containerDescription expectedType ->
        Just $
          opDoc
            <+> "is a single number, but it is used where"
            <+> container
            <+> "of type"
            <+> squotes (prettyExpr expectedType)
            <+> "is expected."
  -- A vector literal with the wrong number of elements.
  (Right (TypeClass HasVecLits), [expectedType, _elemType, INatLiteral actualLength])
    | Just expectedLength <- expectedVectorLength expectedType,
      expectedLength /= actualLength ->
        Just $
          opDoc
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
        Just $
          opDoc
            <+> "has elements of type"
            <+> squotes (prettyExpr actualElemType)
            <> ", but its expected type"
              <+> squotes (prettyExpr expectedType)
              <+> "requires elements of type"
              <+> squotes (prettyExpr requiredElemType)
            <> "."
  _ -> Nothing
  where
    containerDescription :: Expr Builtin -> Maybe (Doc a)
    containerDescription = \case
      IVectorType {} -> Just "a vector"
      ITensorType _ ICons {} -> Just "a tensor"
      _ -> Nothing

    -- The number of elements that a vector literal must have to have the
    -- type, if it is known.
    expectedVectorLength :: Expr Builtin -> Maybe Int
    expectedVectorLength = \case
      IVectorType _ (INatLiteral n) -> Just n
      ITensorType _ (ICons _ (INatLiteral n) _) -> Just n
      _ -> Nothing

    -- The type that the elements of a vector literal must have to have the
    -- type, if it is known.
    requiredElementType :: Expr Builtin -> Maybe (Expr Builtin)
    requiredElementType = \case
      IVectorType tElem _ -> Just tElem
      ITensorType tElem (ICons _ _ dims) -> Just (ITensorType tElem dims)
      _ -> Nothing

    -- Whether the type has been worked out, i.e. is not an unsolved
    -- meta-variable.
    isKnown :: Expr Builtin -> Bool
    isKnown = \case
      Meta {} -> False
      App (Meta {}) _ -> False
      _ -> True

    isNumberLiteralClass :: TypeClass -> Bool
    isNumberLiteralClass = \case
      HasNatLits -> True
      HasRatLits -> True
      _ -> False

module Vehicle.Backend.Solver.UserVariableElimination.Error
  ( diagnoseNonLinearity,
    diagnoseAlternatingQuantifiers,
  )
where

import Control.Monad.IO.Class (MonadIO)
import Data.List.NonEmpty (NonEmpty)
import Data.Set qualified as Set (singleton)
import Vehicle.Compile.Dependency (ProgramRoots, requestedUserDeclarations)
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Type.Subsystem (linearityTypeCheck, polarityTypeCheck)
import Vehicle.Data.Builtin.Linearity
import Vehicle.Data.Builtin.Linearity.Type ()
import Vehicle.Data.Builtin.Polarity
import Vehicle.Data.Builtin.Polarity.Type ()
import Vehicle.Data.Builtin.Standard
import Vehicle.Verify.QueryFormat.Core (QueryFormatID)

diagnoseNonLinearity ::
  forall m.
  (MonadLogger m, MonadIO m) =>
  QueryFormatID ->
  Prog Builtin ->
  DeclProvenance ->
  m (NonEmpty BackendError)
diagnoseNonLinearity queryFormat prog propertyProv@(propertyIdentifier, _) = do
  errorOrOrigin <- diagnoseSpecIncompatiblility prog propertyIdentifier linearityTypeCheck
  let origin = case errorOrOrigin of
        Left err -> DiagnosisFailed err
        Right originType -> case originType of
          Builtin _ (Linearity (NonLinear source)) -> Diagnosed source
          _ -> unexpectedOriginType propertyIdentifier
  return [UnsupportedNonLinearConstraint queryFormat propertyProv origin]

diagnoseAlternatingQuantifiers ::
  forall m.
  (MonadLogger m, MonadIO m) =>
  QueryFormatID ->
  Prog Builtin ->
  DeclProvenance ->
  m (NonEmpty BackendError)
diagnoseAlternatingQuantifiers queryFormat prog propertyProv@(propertyIdentifier, _) = do
  errorOrOrigin <- diagnoseSpecIncompatiblility prog propertyIdentifier polarityTypeCheck
  let origin = case errorOrOrigin of
        Left err -> DiagnosisFailed err
        Right originType -> case originType of
          Builtin _ (Polarity (MixedSequential q p pp2)) -> Diagnosed (q, p, pp2)
          _ -> unexpectedOriginType propertyIdentifier
  return [UnsupportedAlternatingQuantifiers queryFormat propertyProv origin]

diagnoseSpecIncompatiblility ::
  (MonadLogger m) =>
  Prog Builtin ->
  Identifier ->
  (ProgramRoots -> Prog Builtin -> m (Either (NonEmpty FrontendError) (Prog builtin))) ->
  m (Either (NonEmpty FrontendError) (Type builtin))
diagnoseSpecIncompatiblility prog propertyIdentifier typeCheckFn = do
  setCallDepth 0
  logDebug MinDetail $
    "ERROR: found uncompilable property."
      <+> "Switching to diagnostic type-checking mode for"
      <+> quotePretty propertyIdentifier
      <> line

  errorOrLinearityProg <- typeCheckFn (requestedUserDeclarations (Set.singleton propertyIdentifier)) prog
  case errorOrLinearityProg of
    Left err -> return $ Left err
    Right linearityProg -> Right <$> findDeclType propertyIdentifier linearityProg

findDeclType :: (MonadLogger m) => Identifier -> Prog builtin -> m (Expr builtin)
findDeclType propIdent (Main decls) = do
  let maybePropertyType = firstJust getPropertyType decls
  case maybePropertyType of
    Just propertyType -> return propertyType
    Nothing ->
      developerError $
        "Could not find property"
          <+> quotePretty propIdent
          <+> "in program after subtyping."
  where
    getPropertyType :: Decl builtin -> Maybe (Type builtin)
    getPropertyType = \case
      DefFunction info | propIdent == defFunctionIdentifier info -> Just (defFunctionType info)
      _ -> Nothing

unexpectedOriginType :: Identifier -> a
unexpectedOriginType ident =
  developerError $
    "Unexpected secondary type for property" <+> quotePretty ident

module Vehicle.Verify.QueryFormat.VNNLIB where

import Control.Monad (forM)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Version (Version (..))
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (NetworkType (..), modalityComponents)
import Vehicle.Data.Bound (BoundedValue (..), Domain (..), LowerBound (..), UpperBound (..))
import Vehicle.Data.Tensor (HasShape (..), TensorShape)
import Vehicle.Verify.Core
import Vehicle.Verify.QueryFormat.Core
import Vehicle.Verify.QueryFormat.Interface

--------------------------------------------------------------------------------
-- Marabou query format

-- | The query format accepted by the Marabou solver.
vnnlibQueryFormat :: QueryFormat
vnnlibQueryFormat =
  QueryFormat
    { queryFormatID = VNNLibQueries,
      supportsStrictInequalities = True,
      supportsMultipleNetworks = True,
      supportsMultiModalNetworks = True,
      compileVariable = compileVNNLibVar,
      compileQuery = compileVNNLibQuery,
      queryOutputFormat = outputFormat
    }

outputFormat :: ExternalOutputFormat
outputFormat =
  ExternalOutputFormat
    { formatName = pretty VNNLibQueries,
      formatVersion = Just vnnlibVersion,
      commentStyle = Line lineComment,
      emptyLines = True
    }

vnnlibVersion :: Version
vnnlibVersion = Version [2, 0] []

lineComment :: Doc a
lineComment = ";"

-- | Compiles an expression representing a single VNNLib query.
compileVNNLibQuery :: CompileQuery
compileVNNLibQuery _address metaNetwork _variables bounds assertions = do
  networkDocs <- compileNetworks metaNetwork
  assertionDocs <- forM assertions compileQueryAssertion
  let boundsDoc = fmap compileBound bounds
  let assertionsDoc =
        "(vnnlib-version <"
          <> pretty vnnlibVersion
          <> ">)"
          <> line
          <> line
          <> lineComment <+> "Networks"
          <> line
          <> networkDocs
          <> line
          <> line
          <> lineComment <+> "Assertions"
          <> line
          <> vsep assertionDocs
          <> line
          <> line
          <> lineComment <+> "Input bounds"
          <> line
          <> vsep boundsDoc
  return $ layoutAsText assertionsDoc

-- | Compiles all network entries in the MetaNetwork
compileNetworks :: (MonadLogger m) => MetaNetwork -> m (Doc a)
compileNetworks metaNetwork = return $ vsep $ fmap compileNetwork metaNetwork

compileNetwork :: (Name, NetworkContextInfo, Int) -> Doc a
compileNetwork (name, info, apps) = do
  let compileFn = compileNetworkApp name (networkType info)
  vsep (fmap compileFn ([1 .. apps] :: [Int]))

-- | Compiles the declarations for a network query. A multi-modal network
-- has a declaration for each of its inputs and outputs, in the order in which
-- the fields of the corresponding record are declared.
compileNetworkApp :: Name -> NetworkType TensorShape -> Int -> Doc a
compileNetworkApp networkName networkType appIndex = do
  let equalToDoc
        | appIndex > 1 = "(equal-to" <+> compileNetworkName networkName 1 <> ")" <> line
        | otherwise = ""
  let networkVarName = compileNetworkName networkName appIndex
  let compileTensors declaration io modality =
        [ parens (declaration <+> compileNetworkVariableName networkName appIndex io fieldName <+> "real" <+> pretty (shapeOf rep))
          | (fieldName, rep) <- modalityComponents modality
        ]
  let networkInputDocs = compileTensors "declare-input" Input (networkInputType networkType)
  let networkOutputDocs = compileTensors "declare-output" Output (networkOutputType networkType)

  "(declare-network" <+> networkVarName
    <> line
    <> indent
      2
      ( equalToDoc
          <> vsep (networkInputDocs <> networkOutputDocs)
      )
    <> line
    <> ")"

-- | Compile network name. Prefixes an index to all subsequent network applications
compileNetworkName :: Name -> Int -> Doc a
compileNetworkName networkName appIndex
  | appIndex == 1 = pretty networkName
  | otherwise = pretty networkName <> "_" <> pretty appIndex

-- | Compile the name of a network input or output tensor. If the network is
-- multi-modal, the name includes the field the tensor represents.
compileNetworkVariableName :: Name -> Int -> InputOrOutput -> Maybe Name -> Doc a
compileNetworkVariableName networkName appIndex inputOrOutput fieldName =
  compileNetworkName networkName appIndex
    <> "_"
    <> (if inputOrOutput == Input then "X" else "Y")
    <> maybe "" (\field -> "_" <> pretty field) fieldName

-- | Compiles an individual variable
compileVNNLibVar :: CompileQueryVariable
compileVNNLibVar QueryVariableInfo {..} = do
  let networkVariableName = compileNetworkVariableName networkName networkAppIndex inputOrOutput ioFieldName
  let indicesDoc = if null parentVariableIndices then "" else pretty parentVariableIndices
  layoutAsText $ networkVariableName <> indicesDoc

compileBound :: BoundedValue QueryVariable (Domain Rational) -> Doc a
compileBound (BoundedValue var (Domain LowerBound {..} UpperBound {..})) =
  compileAssertion $
    if lowerBoundValue == upperBoundValue
      then compileComparison (pretty var) "==" (prettyRationalAsFloat lowerBoundValue)
      else do
        let lowerRel = compileRel $ inequalityToQueryRelation lowerBoundRel
        let upperRel = compileRel $ inequalityToQueryRelation upperBoundRel
        compileAnd
          [ compileComparison (prettyRationalAsFloat lowerBoundValue) lowerRel (pretty var),
            compileComparison (pretty var) upperRel (prettyRationalAsFloat upperBoundValue)
          ]

compileQueryAssertion :: (MonadLogger m) => QueryAssertion QueryVariable -> m (Doc a)
compileQueryAssertion QueryAssertion {..} = do
  let compiledRel = compileRel rel
  let (headVar NonEmpty.:| tailVars) = lhs
  let compiledLHS = case tailVars of
        [] -> compileCoefVar headVar
        _ -> parens ("+" <+> hsep (fmap compileCoefVar lhs))
  let compiledRHS = prettyRationalAsFloat rhs
  return $ compileAssertion $ compileComparison compiledLHS compiledRel compiledRHS

compileAnd :: [Doc a] -> Doc a
compileAnd xs = parens $ hsep $ "and" : xs

compileComparison :: Doc a -> Doc a -> Doc a -> Doc a
compileComparison lhs rel rhs = parens $ rel <+> lhs <+> rhs

compileAssertion :: Doc a -> Doc a
compileAssertion ass = parens ("assert" <+> ass)

compileRel :: QueryRelation -> Doc a
compileRel = \case
  EqRel -> "=="
  LeRel -> "<="
  GeRel -> ">="
  LtRel -> "<"
  GtRel -> ">"

compileCoefVar :: (Rational, QueryVariable) -> Doc a
compileCoefVar (coef, var)
  | coef == 1 = pretty var
  | coef == -1 = parens ("-" <+> pretty var)
  | otherwise = parens ("*" <+> prettyRationalAsFloat coef <+> pretty var)

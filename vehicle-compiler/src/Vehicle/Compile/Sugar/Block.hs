-- | The declarations that are written as blocks, e.g.
--
-- > parameter n:
-- >   type = Nat
-- >   inferable = True
--
-- The grammar does not know which entries each kind of block may have, so this
-- module checks them and converts the block to a form in which they are explicit.
module Vehicle.Compile.Sugar.Block
  ( Block (..),
    RecordBlock (..),
    NetworkBlock (..),
    NetworkInput (..),
    NetworkOutput (..),
    BlockHeader (..),
    checkBlock,
    checkOptions,
    lookupOption,
    readNatOption,
  )
where

import Control.Monad (foldM, unless)
import Control.Monad.Except (MonadError (..))
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text, unpack)
import Data.Text qualified as Text
import Vehicle.Compile.Error
import Vehicle.Compile.Prelude
import Vehicle.Compile.Sugar.Core
import Vehicle.Syntax.External.Abs qualified as B
import Vehicle.Syntax.Token

--------------------------------------------------------------------------------
-- Blocks

data Block
  = NetworkDecl NetworkBlock
  | -- | The type of the dataset.
    DatasetDecl B.Expr
  | -- | Whether the value of the parameter is inferred, and its type.
    ParameterDecl ParameterSort B.Expr
  | -- | The type of the property, if provided, and its definition.
    PropertyDecl (Maybe B.Expr) B.Expr
  | -- | The fields of the differentiable logic.
    LogicDecl [B.RecordFieldAssign]
  | -- | The fields of the record.
    RecordDecl RecordBlock

data NetworkBlock = NetworkBlock
  { networkBatchDimensions :: DeclaredBatchDimensions,
    networkInputs :: NonEmpty NetworkInput,
    networkOutputs :: NonEmpty NetworkOutput
  }

data NetworkInput = NetworkInput
  { inputName :: B.Name,
    inputType :: B.Expr,
    -- | The value of the `encode` option, along with the name of the option.
    inputEncoding :: Maybe (B.Name, B.Expr)
  }

data NetworkOutput = NetworkOutput
  { outputName :: B.Name,
    outputType :: B.Expr
  }

data RecordBlock = RecordBlock
  { recordSort :: Maybe DefRecordSort,
    recordParameters :: [B.NameBinder],
    recordFields :: [(B.Name, B.Expr)],
    recordOperations :: Set DerivableRecordOperation
  }

-- | Checks that the block is of a known kind and has the entries that it should.
checkBlock ::
  (MonadElab m) =>
  [B.TokBlockKeyword] ->
  B.Name ->
  [B.NameBinder] ->
  [B.BlockEntry] ->
  m Block
checkBlock keywords name parameters entries =
  case fmap tkSymbol keywords of
    ["network"] -> withoutParameters $ do
      let (nested, otherEntries) = partitionNestedBlocks entries
      options <- checkOptionsOnly header [BatchDimensionsOption] otherEntries
      batchDims <- traverse readNatOption (lookupOption BatchDimensionsOption options)
      (inputs, outputs) <- partitionEithers <$> traverse checkNetworkPort nested
      NetworkDecl <$> (NetworkBlock batchDims <$> atLeastOne InputKeyword inputs <*> atLeastOne OutputKeyword outputs)
    ["dataset"] -> withoutParameters $ do
      options <- checkOptionsOnly header [TypeOption] =<< withoutNestedBlocks header entries
      DatasetDecl <$> requireOption header TypeOption options
    ["parameter"] -> withoutParameters $ do
      options <- checkOptionsOnly header [TypeOption, InferableOption] =<< withoutNestedBlocks header entries
      inferable <- maybe (return False) readBoolOption (lookupOption InferableOption options)
      ParameterDecl (if inferable then Inferable else NonInferable) <$> requireOption header TypeOption options
    ["property"] -> withoutParameters $ do
      options <- checkOptionsOnly header [TypeOption, DefinitionOption] =<< withoutNestedBlocks header entries
      let maybeType = snd <$> lookupOption TypeOption options
      PropertyDecl maybeType <$> requireOption header DefinitionOption options
    ["differentiableLogic"] -> withoutParameters $ do
      options <- withoutFields header Nothing =<< withoutNestedBlocks header entries
      -- Which fields a logic must have is checked during scoping.
      _ <- checkDuplicates header options
      return $ LogicDecl [B.FieldAssign n e | (n, e) <- options]
    ["record"] -> checkRecord Nothing
    ["tensor", "record"] -> checkRecord (Just AnnTensor)
    ["typeclass", "record"] -> checkRecord (Just AnnTypeClass)
    kind -> do
      p <- mkProvenance name
      throwError $ UnknownBlockKind p (Text.unwords kind) (tkSymbol name)
  where
    header = BlockHeader (Text.unwords (fmap tkSymbol keywords)) name

    checkRecord sort = do
      flatEntries <- withoutNestedBlocks header entries
      let recordFields = [(n, e) | B.BlockField n _ e <- flatEntries]
      options <- checkOptions header [SupportsOption] [(n, e) | B.BlockOption n e <- flatEntries]
      recordOperations <- maybe (return mempty) readOperations (lookupOption SupportsOption options)
      return $ RecordDecl $ RecordBlock {recordSort = sort, recordParameters = parameters, ..}

    withoutParameters result = case parameters of
      [] -> result
      _ : _ -> do
        p <- mkProvenance name
        throwError $ BlockWithParameters p (headerKind header) (tkSymbol name)

    checkNetworkPort (keyword, portName, portEntries) = do
      let portHeader = BlockHeader (tkSymbol keyword) portName
      case tkSymbol keyword of
        InputKeyword -> Left <$> (checkNetworkInput portHeader =<< withoutNestedBlocks portHeader portEntries)
        OutputKeyword -> Right <$> (checkNetworkOutput portHeader =<< withoutNestedBlocks portHeader portEntries)
        _ -> unexpectedNestedBlock header keyword

    atLeastOne :: (MonadElab m) => Name -> [a] -> m (NonEmpty a)
    atLeastOne keyword = \case
      [] -> do
        p <- mkProvenance name
        throwError $ MissingNetworkPort p (tkSymbol name) keyword
      x : xs -> return $ x :| xs

checkNetworkInput :: (MonadElab m) => BlockHeader -> [B.BlockEntry] -> m NetworkInput
checkNetworkInput header entries = do
  options <- checkOptionsOnly header [TypeOption, EncodeOption] entries
  typ <- requireOption header TypeOption options
  return $ NetworkInput (headerName header) typ (lookupOption EncodeOption options)

checkNetworkOutput :: (MonadElab m) => BlockHeader -> [B.BlockEntry] -> m NetworkOutput
checkNetworkOutput header entries = do
  options <- checkOptionsOnly header [TypeOption] entries
  NetworkOutput (headerName header) <$> requireOption header TypeOption options

--------------------------------------------------------------------------------
-- Entries

-- | The header of a block, used to describe it in errors.
data BlockHeader = BlockHeader
  { headerKind :: Text,
    headerName :: B.Name
  }

type NestedBlock = (B.TokBlockKeyword, B.Name, [B.BlockEntry])

partitionNestedBlocks :: [B.BlockEntry] -> ([NestedBlock], [B.BlockEntry])
partitionNestedBlocks = foldr go ([], [])
  where
    go entry (nested, others) = case entry of
      B.NestedBlock keyword name entries -> ((keyword, name, entries) : nested, others)
      B.BlockOption {} -> (nested, entry : others)
      B.BlockField {} -> (nested, entry : others)

withoutNestedBlocks :: (MonadElab m) => BlockHeader -> [B.BlockEntry] -> m [B.BlockEntry]
withoutNestedBlocks header entries = case partitionNestedBlocks entries of
  ([], others) -> return others
  ((keyword, _, _) : _, _) -> unexpectedNestedBlock header keyword

unexpectedNestedBlock :: (MonadElab m) => BlockHeader -> B.TokBlockKeyword -> m a
unexpectedNestedBlock BlockHeader {..} keyword = do
  p <- mkProvenance keyword
  throwError $ UnexpectedNestedBlock p headerKind (tkSymbol headerName) (tkSymbol keyword)

-- | Checks that all of the entries are options, i.e. use `=` rather than `:`.
-- The names of the allowed options are provided if they are known.
withoutFields :: (MonadElab m) => BlockHeader -> Maybe [Name] -> [B.BlockEntry] -> m [(B.Name, B.Expr)]
withoutFields BlockHeader {..} allowed entries = concat <$> traverse go entries
  where
    go = \case
      B.BlockOption name value -> return [(name, value)]
      B.BlockField name _ _ -> do
        p <- mkProvenance name
        throwError $ case allowed of
          Just names | tkSymbol name `notElem` names -> UnknownBlockOption p headerKind (tkSymbol name) names
          _ -> FieldInsteadOfOption p headerKind (tkSymbol name)
      B.NestedBlock {} -> return []

--------------------------------------------------------------------------------
-- Options

-- | The options, along with the tokens of their names.
type Options = Map Name (B.Name, B.Expr)

checkOptionsOnly :: (MonadElab m) => BlockHeader -> [Name] -> [B.BlockEntry] -> m Options
checkOptionsOnly header allowed entries =
  checkOptions header allowed =<< withoutFields header (Just allowed) entries

-- | Checks that every option is allowed and is only provided once.
checkOptions :: (MonadElab m) => BlockHeader -> [Name] -> [(B.Name, B.Expr)] -> m Options
checkOptions header allowed options = do
  mapM_ checkAllowed options
  checkDuplicates header options
  where
    checkAllowed (name, _) = unless (tkSymbol name `elem` allowed) $ do
      p <- mkProvenance name
      throwError $ UnknownBlockOption p (headerKind header) (tkSymbol name) allowed

checkDuplicates :: (MonadElab m) => BlockHeader -> [(B.Name, B.Expr)] -> m Options
checkDuplicates BlockHeader {..} = foldM add mempty
  where
    add found (name, value)
      | tkSymbol name `Map.member` found = do
          p <- mkProvenance name
          throwError $ DuplicateBlockOption p headerKind (tkSymbol name)
      | otherwise = return $ Map.insert (tkSymbol name) (name, value) found

lookupOption :: Name -> Options -> Maybe (B.Name, B.Expr)
lookupOption = Map.lookup

requireOption :: (MonadElab m) => BlockHeader -> Name -> Options -> m B.Expr
requireOption BlockHeader {..} option options = case lookupOption option options of
  Just (_, value) -> return value
  Nothing -> do
    p <- mkProvenance headerName
    throwError $ MissingBlockOption p headerKind (tkSymbol headerName) option

readBoolOption :: (MonadElab m) => (B.Name, B.Expr) -> m Bool
readBoolOption (name, value) = case value of
  B.Literal (B.BoolLiteral b) -> return $ readBoolLiteral b
  _ -> invalidValue name "either 'True' or 'False'"

readNatOption :: (MonadElab m) => (B.Name, B.Expr) -> m Int
readNatOption (name, value) = case value of
  B.Literal (B.NatLiteral n) -> return $ readNatLiteral n
  _ -> invalidValue name "a natural number, e.g. '1'"

readOperations :: (MonadElab m) => (B.Name, B.Expr) -> m (Set DerivableRecordOperation)
readOperations (name, value) = case value of
  B.VecLiteral _ operations _ -> foldM addOperation mempty operations
  _ -> invalid
  where
    addOperation found = \case
      B.Var operation -> do
        p <- mkProvenance operation
        let operationName = unpack $ tkSymbol operation
        case lookupEnumerable show operationName of
          Nothing -> throwError $ UnknownSupportsOperation p operationName
          Just op
            | op `Set.member` found -> throwError $ DuplicateSupportsOperation p op
            | otherwise -> return $ Set.insert op found
      _ -> invalid

    invalid :: (MonadElab m) => m a
    invalid = invalidValue name "a list of operations, e.g. '[Addition]'"

invalidValue :: (MonadElab m) => B.Name -> Text -> m a
invalidValue name expected = do
  p <- mkProvenance name
  throwError $ InvalidBlockOptionValue p (tkSymbol name) expected

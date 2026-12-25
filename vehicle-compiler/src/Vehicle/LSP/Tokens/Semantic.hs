module Vehicle.LSP.Tokens.Semantic
  ( collectSemanticTokens,
  )
where

import Control.Monad (forM)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Reader (MonadReader, ask, runReaderT)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map qualified as Map
import Data.Maybe (catMaybes)
import Data.Proxy (Proxy (..))
import Language.LSP.Protocol.Types as Lsp
  ( SemanticTokenAbsolute,
    SemanticTokenTypes (..),
  )
import Vehicle.Data.AST.Expr.Scoped
import Vehicle.Data.AST.Prog (GenericProg (..))
import Vehicle.Data.Builtin.Standard
  ( Builtin (..),
  )
import Vehicle.Data.Variable.Bound.Context.Core (lookupIx)
import Vehicle.Data.Variable.Bound.Context.Generic (MonadBoundContext (..), runFreshBoundContextT)
import Vehicle.Data.Variable.Bound.Index (Ix (..))
import Vehicle.Data.Variable.Free.Context (MonadFreeContext, addDeclToContext, getDeclEntry, runFreshFreeContextT)
import Vehicle.LSP.Common
import Vehicle.LSP.Tokens.Common
import Vehicle.Prelude
import Vehicle.Prelude.Logging (runSilentLoggerT)
import Vehicle.Verify.Specification.IO.Read (MonadReadSpecification)

--------------------------------------------------------------------------------
-- API

collectSemanticTokens ::
  (MonadReadSpecification m, MonadUnliftIO m) =>
  FilePath ->
  DeclHeadMap ->
  m [SemanticTokenAbsolute]
collectSemanticTokens filePath declMap = do
  -- TODO: This means a specification has to successfully type check before we can
  -- produce semantic tokens for it, which sucks. We should just do scope checking
  -- here instead.
  moduleResult <- safeLoadModule filePath
  case moduleResult of
    Left _ -> return []
    Right (Left _, _) -> return []
    Right (Right (Main userDecls, builtinModules, _), _) -> do
      let builtinDecls = concat (Map.elems builtinModules)

      (maybeToks, _) <-
        runSilentLoggerT $
          runFreshFreeContextT (Proxy @Builtin) $
            populateFreeContext builtinDecls $
              runFreshBoundContextT (Proxy @(Expr Builtin)) $
                flip runReaderT (filePath, declMap) $
                  collectDeclsTokens userDecls

      return $ catMaybes maybeToks
  where
    populateFreeContext :: (MonadFreeContext Builtin n) => [Decl Builtin] -> n a -> n a
    populateFreeContext [] f = f
    populateFreeContext (d : ds) f = addDeclToContext d $ populateFreeContext ds f

--------------------------------------------------------------------------------
-- Internal types and utilities

type MonadEmitTokens m = MonadReader (FilePath, DeclHeadMap) m

type MonadCollectTokens m =
  ( MonadFreeContext Builtin m,
    MonadBoundContext (Expr Builtin) m,
    MonadEmitTokens m
  )

type BinderDepth = Int

-- drop `ix + 1` binders because we want to drop all binders up to and including binder `ix`
-- e.g. if we want to run in the context of before we added i2, we need to drop i0, i1, and i2 (3 total).
inBinderContext :: (MonadBoundContext (Expr Builtin) m) => Ix -> m a -> m a
inBinderContext ix = dropBindersFromContext (Proxy @(Expr Builtin)) (unIx ix + 1)

emitAt :: (MonadEmitTokens m) => Provenance -> Maybe TokenClass -> m IntermediateSemTok
emitAt p = \case
  Nothing -> return Nothing
  Just tok -> mkTok p tok

mkTok :: (MonadEmitTokens m) => Provenance -> TokenClass -> m IntermediateSemTok
mkTok p tok = do
  (filePath, _) <- ask
  return $ mkTokPure filePath p tok

handledBySyntaxPass :: (Monad m) => m [IntermediateSemTok]
handledBySyntaxPass = return []

--------------------------------------------------------------------------------
-- Token collection:
--
-- We have an arbitrary expression; we need to identify and colour every token
-- inside of it.

collectDeclsTokens :: (MonadCollectTokens m) => [GenericDecl (Expr Builtin)] -> m [IntermediateSemTok]
collectDeclsTokens [] = return []
collectDeclsTokens (d : ds) = do
  declToks <- collectDeclTokens d
  restToks <- addDeclToContext d $ collectDeclsTokens ds
  return $ declToks ++ restToks

collectDeclTokens :: (MonadCollectTokens m) => GenericDecl (Expr Builtin) -> m [IntermediateSemTok]
collectDeclTokens decl = do
  (_, declMap) <- ask
  case Map.lookup (nameOf decl) declMap of
    Just headProvs -> (<>) <$> getHeadToks headProvs <*> getBodyToks
    -- The declarations that the user did not write themselves have the position
    -- of the declaration that they were generated for, whose name is highlighted
    -- by that declaration.
    Nothing -> case decl of
      -- The fields of the records for the inputs and outputs of a network are the
      -- names and types that the user gave them.
      DefRecord {} -> getBodyToks
      DefFunction info -> case defFunctionSort info of
        -- The constructors are the only ones to have positions of their own.
        EnumConstructorDecl -> getHeadToks [provenanceOf decl]
        ProjectionDecl -> return []
        TypeDecl -> return []
        FunctionDecl _ -> return []
      DefPostulate {} -> return []
      DefNetwork {} -> return []
      DefDataset {} -> return []
      DefParameter {} -> return []
      DefEnum {} -> return []
  where
    getHeadToks headProvs = do
      headClass <- classifyDeclHead decl
      traverse (`emitAt` headClass) headProvs

    -- The type of a network with several inputs (or outputs) is a reference to the
    -- record generated for them. The user did not write that reference, so it is
    -- given the position of the network's name and must not be highlighted. Types
    -- that the user did write always start after the network's name.
    collectPortToks port = do
      typeToks <- if isUserWritten (portType port) then collectExprTokens (portType port) else return []
      codingToks <- traverse collectExprTokens (concatMap toList (portCoding port))
      return $ typeToks <> concat codingToks

    isUserWritten expr = startOf (provenanceOf expr) /= startOf (provenanceOf decl)

    getBodyToks = case decl of
      DefPostulate info -> collectExprTokens (defPostulateType info)
      -- The user cannot declare type parameters for a network.
      DefNetwork info -> concat <$> traverse collectPortToks (networkPorts info)
      DefDataset info -> collectExprTokens (defDatasetType info)
      DefParameter info -> collectExprTokens (defParameterType info)
      DefFunction info -> concat <$> traverse collectExprTokens ([defFunctionType info, defFunctionBody info] :: [Expr Builtin])
      DefRecord info -> go (defRecordParameters info)
        where
          go [] = collectFieldsTokens (defRecordFields info)
          go (binder : binders) = do
            binderToks <- collectBinderTokens binder
            restToks <- addBinderToContext binder $ go binders
            return $ binderToks ++ restToks
      DefEnum {} -> return []

collectBinderTokens :: (MonadCollectTokens m) => GenericBinder (Expr Builtin) -> m [IntermediateSemTok]
collectBinderTokens binder
  | wasInsertedByCompiler binder = return []
  | otherwise = do
      exprToks <- collectExprTokens (typeOf binder)
      nameTok <- emitAt (provenanceOf $ binderNamingForm binder) =<< classifyBinderName 0 binder
      return $ nameTok : exprToks

collectExprTokens ::
  (MonadCollectTokens m) =>
  Expr Builtin ->
  m [IntermediateSemTok]
collectExprTokens = \case
  Universe _p _level -> handledBySyntaxPass
  Pi _p binder res -> do
    binderToks <- collectBinderTokens binder
    exprToks <- addBinderToContext binder $ collectExprTokens res
    return $ binderToks ++ exprToks
  Builtin _p _builtin -> handledBySyntaxPass
  BoundVar p ix -> singleton <$> (emitAt p =<< classifyBoundVar 0 ix)
  FreeVar p ident -> singleton <$> (emitAt p =<< classifyFreeVar ident)
  App f args -> do
    fnToks <- collectExprTokens f
    argsToks <- concat <$> traverse collectArgTokens (filter (not . wasInsertedByCompiler) (NonEmpty.toList args))
    return $ fnToks ++ argsToks
  Let _p bound bodyBinder bodyExpr -> do
    boundToks <- collectExprTokens bound
    binderToks <- collectBinderTokens bodyBinder
    bodyToks <- addBinderToContext bodyBinder $ collectExprTokens bodyExpr
    return $ boundToks ++ binderToks ++ bodyToks
  Lam _p binder body -> do
    binderToks <- collectBinderTokens binder
    bodyToks <- addBinderToContext binder $ collectExprTokens body
    return $ binderToks ++ bodyToks
  Record _p _typ fields -> do
    fieldsToks <- collectFieldsTokens fields
    return fieldsToks
  RecordProj p _typ _body _fieldName -> singleton <$> mkTok p (SemanticTokenTypes_Method, [])

collectArgTokens ::
  (MonadCollectTokens m) =>
  Arg Builtin ->
  m [IntermediateSemTok]
collectArgTokens = collectExprTokens . argExpr

collectFieldsTokens ::
  (MonadCollectTokens m) =>
  RecordFields Builtin ->
  m [IntermediateSemTok]
collectFieldsTokens fields =
  concat
    <$> forM
      fields
      ( \(field, fieldValue) -> do
          valueToks <- collectExprTokens fieldValue
          fieldTok <- mkTok (provenanceOf field) (SemanticTokenTypes_Method, [])
          return $ fieldTok : valueToks
      )

--------------------------------------------------------------------------------
-- Token classification:
--
-- We have a single token `foo` of type `bar`, where `bar` is an arbitrary
-- expression; we need to work out what colour to make `foo`.

-- | A note on 'BinderDepth':
-- We need to keep track of how many "binders deep" we are, so we can determine if a BoundVar is an
-- element of Type, or merely an element of something which is an element of Type.
--
-- For example, consider the following:
--
--   identity (T : Type) (x : T) = x
--
-- T is a Type, x is a T; x is not a Type.
--
-- Without tracking BinderDepth, x would resolve to T which would resolve to Type (Universe), so x
-- would be highlighted the same as T. Instead, when x resolves to T, it does so with an incremented
-- BinderDepth, so when T resolves to Type, it knows it is not the first one in the binder chain.
-- I'm sure there is a more elegant solution to this, and there are probably edge cases I haven't
-- considered, but this will do for now.
classifyTokenOfType :: (MonadCollectTokens m) => BinderDepth -> Expr Builtin -> m (Maybe TokenClass)
classifyTokenOfType depth = \case
  Universe {}
    | depth > 0 -> return $ Just (SemanticTokenTypes_Variable, [])
    | otherwise -> return $ Just (SemanticTokenTypes_Type, [])
  Pi _ binder res
    | wasInsertedByCompiler binder -> addBinderToContext binder $ classifyTokenOfType depth res
    | otherwise -> return $ Just (SemanticTokenTypes_Function, [])
  Builtin _ _builtin -> return $ Just (SemanticTokenTypes_Variable, [])
  BoundVar _ ix -> classifyBoundVar (depth + 1) ix
  FreeVar _ ident -> do
    decl <- getDeclEntry (Proxy @Builtin) ident
    case decl of
      DefPostulate {} -> return $ Just (SemanticTokenTypes_Variable, [])
      DefNetwork {} -> return $ Just (SemanticTokenTypes_Variable, [])
      DefDataset {} -> return $ Just (SemanticTokenTypes_Variable, [])
      DefParameter {} -> return $ Just (SemanticTokenTypes_Variable, [])
      DefFunction info -> classifyTokenOfType depth (defFunctionBody info)
      DefRecord {} -> return $ Just (SemanticTokenTypes_Variable, [])
      DefEnum {} -> return $ Just (SemanticTokenTypes_Variable, [])
  App f _args -> classifyTokenOfType depth f
  Let _ _bound bodyBinder bodyExpr -> addBinderToContext bodyBinder $ classifyTokenOfType depth bodyExpr
  Lam _ binder body -> addBinderToContext binder $ classifyTokenOfType depth body
  Record _ typ _fields -> classifyTokenOfType depth typ
  RecordProj _ _typ _body _fieldName -> return $ Just (SemanticTokenTypes_Method, [])

classifyDeclHead :: (MonadCollectTokens m) => GenericDecl (Expr Builtin) -> m (Maybe TokenClass)
classifyDeclHead = \case
  DefPostulate info -> classifyTokenOfType 0 (defPostulateType info)
  DefNetwork info -> classifyTokenOfType 0 (networkFunctionType info)
  DefDataset info -> classifyTokenOfType 0 (defDatasetType info)
  DefParameter info -> classifyTokenOfType 0 (defParameterType info)
  DefFunction (DefFunctionInfo _ _ s _ t _) -> do
    -- Record accesses (e.g. `pair.left`) should render the `.left` part as a Method, not a Function
    let fixProjectionTokenType tok@(_typ, mods) = case s of
          ProjectionDecl -> (Lsp.SemanticTokenTypes_Method, mods)
          EnumConstructorDecl -> (Lsp.SemanticTokenTypes_EnumMember, mods)
          _ -> tok
    classifyTokenOfType 0 t <&> fmap fixProjectionTokenType
  DefRecord {} -> return $ Just (SemanticTokenTypes_Type, [])
  DefEnum {} -> return $ Just (SemanticTokenTypes_Enum, [])

classifyBinderName :: (MonadCollectTokens m) => BinderDepth -> GenericBinder (Expr Builtin) -> m (Maybe TokenClass)
classifyBinderName depth b = classifyTokenOfType depth (typeOf b)

classifyBoundVar :: (MonadCollectTokens m) => BinderDepth -> Ix -> m (Maybe TokenClass)
classifyBoundVar depth ix = do
  ctx <- getBoundCtx (Proxy @(Expr Builtin))
  case lookupIx ctx ix of
    Nothing -> return Nothing
    Just binder -> inBinderContext ix $ classifyBinderName depth binder

classifyFreeVar :: (MonadCollectTokens m) => Identifier -> m (Maybe TokenClass)
classifyFreeVar ident = do
  decl <- getDeclEntry (Proxy @Builtin) ident
  classifyDeclHead decl

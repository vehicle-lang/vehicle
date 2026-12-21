{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Vehicle.Compile.Monomorphisation
  ( DeclarationFilter,
    DefaultArguments,
    monomorphiseKeepingOpaque,
  )
where

import Control.Monad (forM_)
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks)
import Control.Monad.State
  ( MonadState (..),
    gets,
    modify,
    runStateT,
  )
import Control.Monad.Writer.Strict (MonadWriter (..), runWriterT)
import Data.Bifunctor (Bifunctor (..))
import Data.Bitraversable (bitraverse)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (Foldable (..), traverse_)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.List (nub, partition)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set (fromList, insert, intersection, isSubsetOf, member, unions)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Vehicle.Compile.Prelude
import Vehicle.Compile.Print (prettyExternal, prettyFriendly, prettyFriendlyEmptyCtx, prettyVerbose)
import Vehicle.Data.Builtin.Interface.Print
import Vehicle.Data.Hashing ()

--------------------------------------------------------------------------------
-- Public interface

-- Example of where you can't expand out literal casts until
-- monomorphisation has been completed.
--
-- n : {{HasNatLiterals t}} -> t
-- n = 1
--
-- t : Rat
-- t = n {{fromNatToRat}}

-- | Monomorphises the program, by creating a copy of each polymorphic
-- function per concrete type it is used with. The opaque declarations are
-- never specialised, and are kept unchanged if they are used or are roots.
-- Opaque declarations may also be used by builtins, as given by the provided
-- function.
--
-- This is not very sophisticated at the moment. If it needs to be improved
-- then "Featherweight Go" by Griesemer et al.
-- (http://mrg.doc.ic.ac.uk/publications/featherweight-go/main.pdf) is a good
-- starting point.
--
-- The values of the implicit and instance arguments of a polymorphic
-- declaration are usually determined by its applications. A polymorphic root
-- that has no applications is instead specialised to the default values of
-- these arguments, as given by the provided function. The roots for which
-- there are no default values are removed from the program, and are returned
-- alongside it, in the order they appear in the program.
monomorphiseKeepingOpaque ::
  forall m builtin.
  (MonadLogger m, Hashable builtin, PrintableBuiltin builtin) =>
  Prog builtin ->
  (builtin -> [Identifier]) ->
  DefaultArguments builtin ->
  DeclarationFilter builtin ->
  DeclarationFilter builtin ->
  m (Prog builtin, [Decl builtin])
monomorphiseKeepingOpaque prog builtinReferences defaultArgumentsOf opaqueDecls rootDecls =
  logCompilerSection2 MinDetail "monomorphisation" $ do
    let initialState = CollectState mempty []
    let env = CollectEnv builtinReferences defaultArgumentsOf
    let collect = runReaderT (runWriterT (monomorphiseProg opaqueDecls rootDecls prog)) env
    ((placedDecls, substitutions), finalState) <- runStateT collect initialState
    replacedDecls <- runReaderT (traverse (bitraverse replaceInPlacement replacePreviousApplications) placedDecls) substitutions
    let result = Main (placeDecls replacedDecls)
    logCompilerPassOutput $ prettyExternal result
    return (result, unspecialisableRoots finalState)

--------------------------------------------------------------------------------
-- Backward pass - collects the sites for monomorphisation

-- | Should a declaration be kept in the program even if it is unused?
type DeclarationFilter builtin = Decl builtin -> Bool

-- | Finds the default values of the implicit and instance arguments of a
-- polymorphic declaration, if there are any. This is passed in, rather than
-- monomorphisation depending on the type-checker that finds them.
type DefaultArguments builtin = forall n. (MonadLogger n) => Decl builtin -> n (Maybe [Arg builtin])

-- | Where a declaration produced by monomorphisation goes in the program.
data Placement builtin
  = -- | Where the declaration it was produced from was.
    InPlace
  | -- | Where the declaration it was produced from was, or immediately after
    -- the last declaration that the arguments refer to if that is later. The
    -- copies of a declaration specialised to the arguments of its
    -- applications are placed like this, as they refer to what the original
    -- declaration refers to and to what the arguments refer to. The arguments
    -- may refer to declarations that come after the original declaration,
    -- e.g. when a declaration in the standard library is applied to an
    -- instance in the user's program.
    AfterArguments [Arg builtin]

-- | The environment of the backward pass.
data CollectEnv builtin = CollectEnv
  { -- | The declarations that each builtin refers to.
    builtinReferences :: builtin -> [Identifier],
    defaultArgumentsOf :: DefaultArguments builtin
  }

-- | Applications of monomorphisable functions
type CandidateApplications builtin = Map Identifier (NonEmpty [Arg builtin])

-- | Solution identifier for a candidate monomorphisation application
type SubsitutionSolutions builtin = Map Identifier (Type builtin, HashMap [Arg builtin] Identifier)

-- | The state of the backward pass.
data CollectState builtin = CollectState
  { -- | The applications of the declarations found so far.
    candidateApplications :: CandidateApplications builtin,
    -- | The polymorphic roots found so far that have no applications, and so
    -- can't be specialised. As the declarations are traversed in reverse,
    -- these are in the order they appear in the program.
    unspecialisableRoots :: [Decl builtin]
  }

type MonadCollect builtin m =
  ( MonadLogger m,
    MonadState (CollectState builtin) m,
    MonadReader (CollectEnv builtin) m,
    MonadWriter (SubsitutionSolutions builtin) m,
    Hashable builtin,
    PrintableBuiltin builtin
  )

monomorphiseProg ::
  (MonadCollect builtin m) =>
  DeclarationFilter builtin ->
  DeclarationFilter builtin ->
  Prog builtin ->
  m [(Placement builtin, Decl builtin)]
monomorphiseProg opaqueDecls rootDecls (Main decls) = do
  logCompilerSection2 MaxDetail "collecting monomorphisation sites" $ do
    monoedDecls <- traverse (monomorphiseDecls opaqueDecls rootDecls) (reverse decls)
    return $ reverse $ concat monoedDecls

monomorphiseDecls ::
  (MonadCollect builtin m) =>
  DeclarationFilter builtin ->
  DeclarationFilter builtin ->
  Decl builtin ->
  m [(Placement builtin, Decl builtin)]
monomorphiseDecls opaqueDecls rootDecls decl
  | opaqueDecls decl = do
      let ident = identifierOf decl
      isUsed <- gets (Map.member ident . candidateApplications)
      modifyApplications (Map.delete ident)
      if isUsed || rootDecls decl
        then do
          collectReferences decl
          return [(InPlace, decl)]
        else return []
  | otherwise = do
      let ident = identifierOf decl
      logCompilerSection2 MaxDetail (quotePretty ident) $ do
        logDebug MaxDetail $ prettyExternal decl <> line
        newDecls <- monomorphiseDecl rootDecls decl
        forM_ newDecls (collectReferences . snd)
        return newDecls

monomorphiseDecl ::
  (MonadCollect builtin m) =>
  DeclarationFilter builtin ->
  Decl builtin ->
  m [(Placement builtin, Decl builtin)]
monomorphiseDecl rootDecls decl =
  logCompilerSection2 MaxDetail "monomorphising based on previous applications" $ do
    let ident = identifierOf decl
    maybeApplications <- gets (Map.lookup ident . candidateApplications)
    result <- case maybeApplications of
      Nothing -> handleUnusedDecl rootDecls decl
      Just apps -> handleUsedDecl apps decl
    modifyApplications (Map.delete ident)
    return result

handleUsedDecl ::
  (MonadCollect builtin m) =>
  NonEmpty [Arg builtin] ->
  Decl builtin ->
  m [(Placement builtin, Decl builtin)]
handleUsedDecl applications decl = do
  logDebug MaxDetail $
    "Found applications:"
      <> line
      <> indent 2 (prettyMultiLineList $ NonEmpty.toList (fmap prettyVerbose applications))

  case decl of
    DefFunction info@(DefFunctionInfo _ ident _ _ typ _) -> do
      -- Applications whose arguments refer to variables bound locally (e.g. the
      -- implicit arguments of the fields of the differentiable logic records)
      -- can't be specialised, so the original declaration is kept for them.
      let (monomorphisations, openApplications) =
            partition (all (isClosed . argExpr)) (calculateMonomorphisations typ applications)
      let keepOriginal = not (null openApplications)

      logDebug MaxDetail $
        "Unique monomorphisable applications:"
          <> line
          <> indent 2 (prettyMultiLineList (fmap prettyVerbose monomorphisations))

      let numberOfApplications = length monomorphisations
      let allFreeVarsInArgs = Set.unions (freeVarsIn . argExpr <$> concat monomorphisations)
      let createNewName = keepOriginal || numberOfApplications > 1 || ident `Set.member` allFreeVarsInArgs
      monomorphisationResults <- traverse (performMonomorphisation info createNewName) monomorphisations
      tell (Map.singleton ident (typ, HashMap.fromList (fmap snd monomorphisationResults)))
      let placedNewDecls = [(AfterArguments args, newDecl) | (newDecl, (args, _)) <- monomorphisationResults]
      return $ if keepOriginal then (InPlace, decl) : placedNewDecls else placedNewDecls
    _ -> do
      logDebug MaxDetail "Not monomorphising as an abstract declaration"
      return [(InPlace, decl)]

handleUnusedDecl ::
  (MonadCollect builtin m) =>
  DeclarationFilter builtin ->
  Decl builtin ->
  m [(Placement builtin, Decl builtin)]
handleUnusedDecl keepDecl decl = do
  logDebug MaxDetail $ "No applications of declaration" <+> quotePretty (identifierOf decl) <+> "found."

  if keepDecl decl
    then
      if isPolymorphicDecl decl
        then do
          env <- ask
          maybeDefaultArgs <- defaultArgumentsOf env decl
          case maybeDefaultArgs of
            Just args -> do
              logDebug MaxDetail "Specialising polymorphic root using its default arguments"
              handleUsedDecl (args NonEmpty.:| []) decl
            Nothing -> do
              logDebug MaxDetail "Unable to specialise polymorphic root"
              modify (\st -> st {unspecialisableRoots = decl : unspecialisableRoots st})
              return []
        else do
          logDebug MaxDetail "Keeping declaration"
          return [(InPlace, decl)]
    else do
      logDebug MaxDetail "Discarding declaration"
      return []

calculateMonomorphisations ::
  (Eq builtin) =>
  Type builtin ->
  NonEmpty [Arg builtin] ->
  [[Arg builtin]]
calculateMonomorphisations declType allApplications = do
  let calculateMonomorphisation = obtainArgsToMonomorphise declType
  let monomorphisations = fmap (fst . calculateMonomorphisation) allApplications
  -- This is inefficient and not strictly semantically correct.
  -- Semantic equality is difficult however.
  let uniqueMonomorphisations = nub $ NonEmpty.toList monomorphisations
  toList uniqueMonomorphisations

performMonomorphisation ::
  (MonadCollect builtin m) =>
  DefFunctionInfo (Expr builtin) ->
  Bool ->
  [Arg builtin] ->
  m (Decl builtin, ([Arg builtin], Identifier))
performMonomorphisation info@(DefFunctionInfo _ ident _ _ typ body) createNewName args = do
  newIdent <-
    if createNewName
      then changeName ident <$> getMonomorphisedName (nameOf ident) args
      else return ident
  (newType, newBody) <- substituteArgsThrough (typ, body, args)
  let newDecl =
        DefFunction
          info
            { defFunctionIdentifier = newIdent,
              defFunctionType = newType,
              defFunctionBody = newBody
            }
  logDebug MaxDetail $ "Result:" <> lineIndent (prettyFriendly newDecl)
  return (newDecl, (args, newIdent))

substituteArgsThrough ::
  (MonadCollect builtin m) =>
  (Expr builtin, Expr builtin, [Arg builtin]) ->
  m (Expr builtin, Expr builtin)
substituteArgsThrough = \case
  (t, e, []) -> return (t, e)
  (Pi _ _ t, Lam _ _ e, arg : args) -> do
    let expr = argExpr arg
    let t' = expr `substDBInto` t
    let e' = expr `substDBInto` e
    substituteArgsThrough (t', e', args)
  (t, e, args) ->
    developerError $
      "Unexpected type/body of function undergoing monomorphisation"
        <+> line
        <> prettyVerbose t
        <> line
        <> prettyVerbose e
        <> line
        <> prettyVerbose args

collectReferences :: forall builtin m. (MonadCollect builtin m) => Decl builtin -> m ()
collectReferences decl =
  logCompilerSection2 MaxDetail ("collecting internal applications for" <+> quotePretty (identifierOf decl)) $ do
    traverse_ (traverseFreeVarsM (const id) collectReference) decl
    traverse_ (traverseBuiltinsM collectBuiltinReferences) decl
  where
    collectBuiltinReferences :: BuiltinUpdate m Void Void builtin builtin
    collectBuiltinReferences p b args = do
      references <- asks (`builtinReferences` b)
      traverse_ (`foundApplication` []) references
      return $ normAppList (Builtin p b) args

    collectReference :: FreeVarUpdate m Void Void builtin
    collectReference recGo p ident args = do
      args' <- traverse (traverse recGo) args
      foundApplication ident args'
      return $ normAppList (FreeVar p ident) args

    foundApplication :: Identifier -> [Arg builtin] -> m ()
    foundApplication ident args = do
      logDebug MaxDetail $
        "Found application:"
          <> line
          <> indent
            2
            ( "function: " <+> pretty ident
                <> line
                <> "arguments:" <+> prettyVerbose args
            )
      modifyApplications (Map.insertWith (<>) ident (args NonEmpty.:| []))

modifyApplications ::
  (MonadState (CollectState builtin) m) =>
  (CandidateApplications builtin -> CandidateApplications builtin) ->
  m ()
modifyApplications f = modify (\st -> st {candidateApplications = f (candidateApplications st)})

--------------------------------------------------------------------------------
-- Forward pass - insert the monorphised identifiers

type MonadInsert builtin m =
  ( MonadLogger m,
    MonadReader (SubsitutionSolutions builtin) m,
    Hashable builtin,
    PrintableBuiltin builtin
  )

replacePreviousApplications ::
  forall builtin m.
  (MonadInsert builtin m) =>
  Decl builtin ->
  m (Decl builtin)
replacePreviousApplications decl =
  logCompilerSection2 MaxDetail ("applying monomorphisation sites in" <+> quotePretty (identifierOf decl)) $ do
    traverse replaceApplications decl

-- | The arguments that a copy was specialised to may themselves contain
-- applications that have been specialised.
replaceInPlacement ::
  (MonadInsert builtin m) =>
  Placement builtin ->
  m (Placement builtin)
replaceInPlacement = \case
  InPlace -> return InPlace
  AfterArguments args -> AfterArguments <$> traverse (traverse replaceApplications) args

replaceApplications ::
  forall builtin m.
  (MonadInsert builtin m) =>
  Expr builtin ->
  m (Expr builtin)
replaceApplications = traverseFreeVarsM (const id) replaceCandidateApplication
  where
    replaceCandidateApplication :: FreeVarUpdate m Void Void builtin
    replaceCandidateApplication recGo p ident args = do
      maybeSolution <- asks (Map.lookup ident)
      case maybeSolution of
        Nothing -> do
          args' <- traverseArgs recGo args
          return $ normAppList (FreeVar p ident) args'
        Just (typ, applications) -> do
          logCompilerSection2 MaxDetail "replacing monomorphised application" $ do
            logDebug MaxDetail $ "function: " <+> pretty ident
            logDebug MaxDetail $ "arguments:" <+> prettyVerbose args
            let (argsToMono, remainingArgs) = obtainArgsToMonomorphise typ args
            logDebug MaxDetail $ "arguments-to-mono:" <+> prettyVerbose argsToMono
            logDebug MaxDetail $ "remaining-mono:" <+> prettyVerbose remainingArgs
            case HashMap.lookup argsToMono applications of
              Nothing
                | all (isClosed . argExpr) argsToMono -> developerError $ "Missing application of" <+> pretty ident
                | otherwise -> do
                    args' <- traverseArgs recGo args
                    return $ normAppList (FreeVar p ident) args'
              Just newIdent -> do
                remainingArgs' <- traverse (traverse recGo) remainingArgs
                return $ normAppList (FreeVar p newIdent) remainingArgs'

getMonomorphisedName ::
  (MonadCollect builtin m) =>
  Text ->
  [Arg builtin] ->
  m Text
getMonomorphisedName name args = do
  let implicits = mapMaybe getImplicitArg args
  let parts = name : fmap (toIdentifierPart . getImplicitName) implicits
  return $ Text.intercalate "__" parts

getImplicitName :: (PrintableBuiltin builtin) => Type builtin -> Text
getImplicitName t = layoutAsText $ prettyFriendlyEmptyCtx t

-- | Converts the printed form of an argument into a fragment of a name that is
-- a valid identifier in the languages we compile to (e.g. Python), e.g.
-- `Tensor Real [2, 3]` becomes `Tensor_Real_2_3`. Each run of other characters
-- becomes a single `_`, so the fragment never contains `__`, which is used to
-- join the fragments together.
toIdentifierPart :: Text -> Text
toIdentifierPart =
  Text.intercalate "_"
    . filter (not . Text.null)
    . Text.split (not . isIdentifierChar)
    . Text.replace "\\" "lam"
    . Text.replace "->" " to "
  where
    isIdentifierChar c = isAsciiUpper c || isAsciiLower c || isDigit c

--------------------------------------------------------------------------------
-- Placement

-- | A declaration, together with the declarations in the program it must be
-- placed after.
type DeclWithDependencies builtin = (Decl builtin, Set Identifier)

-- | Assembles the program from the declarations in the order they were
-- produced in, except that a copy placed after its arguments that refer to
-- declarations that haven't been emitted yet waits until they have been.
-- The order of the other declarations is unchanged.
placeDecls :: forall builtin. [(Placement builtin, Decl builtin)] -> [Decl builtin]
placeDecls placedDecls = go mempty [] (fmap withDependencies placedDecls)
  where
    -- Only the declarations in the program can be waited for.
    declared :: Set Identifier
    declared = Set.fromList (fmap (identifierOf . snd) placedDecls)

    withDependencies :: (Placement builtin, Decl builtin) -> DeclWithDependencies builtin
    withDependencies (placement, decl) = case placement of
      InPlace -> (decl, mempty)
      AfterArguments args ->
        let references = foldMap (freeVarsIn . argExpr) args
         in (decl, Set.intersection declared references)

    isReady :: Set Identifier -> DeclWithDependencies builtin -> Bool
    isReady emitted (_, dependencies) = dependencies `Set.isSubsetOf` emitted

    -- The waiting declarations are those that refer to declarations that
    -- haven't been emitted yet, in their original order.
    go :: Set Identifier -> [DeclWithDependencies builtin] -> [DeclWithDependencies builtin] -> [Decl builtin]
    go emitted waiting = \case
      []
        | null waiting -> []
        | otherwise -> developerError $ "Cyclic dependencies between the copies of declarations" <+> pretty (fmap (identifierOf . fst) waiting)
      next : rest
        | isReady emitted next -> emit emitted waiting rest next
        | otherwise -> go emitted (waiting <> [next]) rest

    -- Emits the declaration, followed by any waiting declarations that are
    -- now ready.
    emit :: Set Identifier -> [DeclWithDependencies builtin] -> [DeclWithDependencies builtin] -> DeclWithDependencies builtin -> [Decl builtin]
    emit emitted waiting rest (decl, _) =
      let emitted' = Set.insert (identifierOf decl) emitted
       in decl : case break (isReady emitted') waiting of
            (_, []) -> go emitted' waiting rest
            (before, ready : after) -> emit emitted' (before <> after) rest ready

--------------------------------------------------------------------------------
-- Utilities

-- | Whether the declaration takes implicit or instance arguments, and so can
-- only be specialised via the applications of it elsewhere in the program.
isPolymorphicDecl :: Decl builtin -> Bool
isPolymorphicDecl = \case
  DefFunction DefFunctionInfo {defFunctionType = Pi _ binder _} -> not (isExplicit binder)
  _ -> False

-- | Whether the expression contains no variables bound outside of it.
isClosed :: Expr builtin -> Bool
isClosed = null . boundVariablesIn 0

obtainArgsToMonomorphise ::
  forall builtin.
  Type builtin ->
  [Arg builtin] ->
  ([Arg builtin], [Arg builtin])
obtainArgsToMonomorphise typ appArgs =
  fromMaybe ([], appArgs) (go typ appArgs)
  where
    go :: Type builtin -> [Arg builtin] -> Maybe ([Arg builtin], [Arg builtin])
    go t args = case (t, args) of
      (Pi _ binder result, a : as)
        | not (isExplicit binder) ->
            Just $ maybe ([a], as) (first (a :)) (go result as)
      _ -> Nothing

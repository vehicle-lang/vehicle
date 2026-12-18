-- | The conversion to JSON of the boolean trees of the search backend.
module Vehicle.Backend.Loss.JSON
  ( convertToJSONSearchProg,
    convertFromJSONSearchProg,
  )
where

import Data.Aeson (ToJSON (..), genericToJSON)
import Data.List.NonEmpty (fromList, toList)
import GHC.Generics (Generic)
import Vehicle.Backend.LossSearch qualified as L (BooleanTree (..))
import Vehicle.Compile.Error (MonadBackend)
import Vehicle.Compile.Prelude qualified as S (Prog)
import Vehicle.Data.Builtin.Standard.Core (Builtin)
import Vehicle.Data.Code.BooleanExpr qualified as P
import Vehicle.Data.Code.JSON (JProg, convertFromJSONProg, convertToJSONProg)
import Vehicle.Data.MaybeTrivial
import Vehicle.Prelude (HasName (..), Identifier (..), Name, Provenance, jsonOptions, userModulePath)
import Vehicle.Prelude.Error (developerError)
import Vehicle.Verify.Specification (Property, QuerySet (..))

--------------------------------------------------------------------------------
-- Public methods
--------------------------------------------------------------------------------

convertToJSONSearchProg :: (MonadBackend m) => ([L.BooleanTree], S.Prog Builtin) -> m JSearchProg
convertToJSONSearchProg (booleanTrees, prog) =
  SearchMain (fmap convertBooleanTree booleanTrees) <$> convertToJSONProg prog

convertFromJSONSearchProg :: JSearchProg -> ([L.BooleanTree], S.Prog Builtin)
convertFromJSONSearchProg = fromJSearchProg

--------------------------------------------------------------------------------
-- The AST exported to JSON
--------------------------------------------------------------------------------

data JSearchProg = SearchMain
  { trees :: [JBooleanTree],
    program :: JProg
  }
  deriving stock (Generic)

data JBooleanTree
  = BooleanTree Provenance Name JBooleanExpr
  deriving stock (Generic)

data JBooleanExpr
  = Conjunct [JBooleanExpr]
  | Disjunct [JBooleanExpr]
  | NonTrivialQuery Bool [Name]
  | TrivialQuery Bool
  deriving stock (Generic)

instance ToJSON JSearchProg where
  toJSON = genericToJSON jsonOptions

instance ToJSON JBooleanTree where
  toJSON = genericToJSON jsonOptions

instance ToJSON JBooleanExpr where
  toJSON = genericToJSON jsonOptions

--------------------------------------------------------------------------------
-- Conversion to JSON
--------------------------------------------------------------------------------

convertBooleanTree :: L.BooleanTree -> JBooleanTree
convertBooleanTree (L.BooleanTree p ident expr) =
  BooleanTree p (nameOf ident) (convertProperty expr)

convertProperty :: Property Name -> JBooleanExpr
convertProperty = \case
  NonTrivial expr -> convertBooleanExpr expr
  Trivial bool -> TrivialQuery bool

convertBooleanExpr :: P.BooleanExpr (QuerySet Name) -> JBooleanExpr
convertBooleanExpr = \case
  P.Conjunct es -> Conjunct $ toList $ P.unConjunctAll $ fmap convertBooleanExpr es
  P.Disjunct es -> Disjunct $ toList $ P.unDisjunctAll $ fmap convertBooleanExpr es
  P.Query (QuerySet negated disjuncts) -> NonTrivialQuery negated (toList $ P.unDisjunctAll disjuncts)

--------------------------------------------------------------------------------
-- Conversion back (for printing purposes)
--------------------------------------------------------------------------------

fromJSearchProg :: JSearchProg -> ([L.BooleanTree], S.Prog Builtin)
fromJSearchProg = \case
  SearchMain booleanTrees prog ->
    let booleanTrees' = fmap fromJBooleanTree booleanTrees
        prog' = convertFromJSONProg prog
     in (booleanTrees', prog')

fromJBooleanTree :: JBooleanTree -> L.BooleanTree
fromJBooleanTree = \case
  BooleanTree p name expr ->
    let ident = Identifier userModulePath name
        expr' = case expr of
          TrivialQuery bool -> Trivial bool
          _ -> NonTrivial $ fromJBooleanExpr expr
     in L.BooleanTree p ident expr'

fromJBooleanExpr :: JBooleanExpr -> P.BooleanExpr (QuerySet Name)
fromJBooleanExpr = \case
  Conjunct es -> P.Conjunct $ P.ConjunctAll $ fromList (fmap fromJBooleanExpr es)
  Disjunct es -> P.Disjunct $ P.DisjunctAll $ fromList (fmap fromJBooleanExpr es)
  NonTrivialQuery negated names -> P.Query (QuerySet negated (P.DisjunctAll $ fromList names))
  TrivialQuery _ -> developerError "Should not encounter a TrivialQuery here as these are handled separately"

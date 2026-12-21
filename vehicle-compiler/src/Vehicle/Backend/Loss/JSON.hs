-- | The conversion to JSON of the output of the search backend.
module Vehicle.Backend.Loss.JSON
  ( convertToJSONSearchProg,
    JSearchProg,
  )
where

import Data.Aeson (ToJSON (..), genericToJSON)
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import Vehicle.Backend.LossSearch (BooleanTree)
import Vehicle.Compile.Error (MonadBackend)
import Vehicle.Compile.Prelude qualified as S (Prog)
import Vehicle.Data.Builtin.Standard.Core (Builtin)
import Vehicle.Data.Code.JSON (JProg, convertToJSONProg)
import Vehicle.Prelude (jsonOptions)

--------------------------------------------------------------------------------
-- Public methods
--------------------------------------------------------------------------------

convertToJSONSearchProg :: (MonadBackend m) => ([BooleanTree], S.Prog Builtin) -> m JSearchProg
convertToJSONSearchProg (booleanTrees, prog) =
  SearchMain booleanTrees <$> convertToJSONProg prog

--------------------------------------------------------------------------------
-- The AST exported to JSON
--------------------------------------------------------------------------------

data JSearchProg = SearchMain
  { trees :: [BooleanTree],
    program :: JProg
  }
  deriving stock (Generic)

instance ToJSON JSearchProg where
  toJSON = genericToJSON jsonOptions

-- | Prints only the program, not the boolean trees.
instance Pretty JSearchProg where
  pretty = pretty . program

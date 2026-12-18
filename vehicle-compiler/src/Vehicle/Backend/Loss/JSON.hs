-- | The conversion to JSON of the output of the search backend.
module Vehicle.Backend.Loss.JSON
  ( convertToJSONSearchProg,
    convertFromJSONSearchProg,
  )
where

import Data.Aeson (ToJSON (..), genericToJSON)
import GHC.Generics (Generic)
import Vehicle.Backend.LossSearch (BooleanTree)
import Vehicle.Compile.Error (MonadBackend)
import Vehicle.Compile.Prelude qualified as S (Prog)
import Vehicle.Data.Builtin.Standard.Core (Builtin)
import Vehicle.Data.Code.JSON (JProg, convertFromJSONProg, convertToJSONProg)
import Vehicle.Prelude (jsonOptions)

--------------------------------------------------------------------------------
-- Public methods
--------------------------------------------------------------------------------

convertToJSONSearchProg :: (MonadBackend m) => ([BooleanTree], S.Prog Builtin) -> m JSearchProg
convertToJSONSearchProg (booleanTrees, prog) =
  SearchMain booleanTrees <$> convertToJSONProg prog

-- | Converts back from JSON, for printing purposes.
convertFromJSONSearchProg :: JSearchProg -> ([BooleanTree], S.Prog Builtin)
convertFromJSONSearchProg (SearchMain booleanTrees prog) =
  (booleanTrees, convertFromJSONProg prog)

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

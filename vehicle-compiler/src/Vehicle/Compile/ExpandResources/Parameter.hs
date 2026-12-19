module Vehicle.Compile.ExpandResources.Parameter
  ( isIndexParameter,
    parseParameterValue,
  )
where

import Control.Monad (when)
import Control.Monad.Except (MonadError (..))
import Data.Text (pack)
import Data.Text qualified as Text
import Data.Text.Read (decimal, rational, signed)
import Vehicle.Compile.Error
import Vehicle.Compile.ExpandResources.Core
import Vehicle.Compile.Normalise.Force
import Vehicle.Compile.Normalise.TypedValue
import Vehicle.Compile.Prelude
import Vehicle.Compile.Resource (ParameterType (..))
import Vehicle.Compile.Resource.Extract (getParameterType)
import Vehicle.Data.Builtin.Standard
import Vehicle.Data.Code.ForcedValue
import Vehicle.Data.Code.Interface
import Vehicle.Data.Real (ExtendedRational (..))
import Vehicle.Data.Variable.Bound.Context.Name (runFreshNameBoundContextT)

--------------------------------------------------------------------------------
-- Parameter parsing

-- | Whether the parameter is an index, and so its type depends on its size.
isIndexParameter :: (MonadExpandResources m) => Type Builtin -> m Bool
isIndexParameter parameterType = do
  parameterSort <- getParameterType $ Unforced emptyBoundEnv parameterType
  return $ case parameterSort of
    ParameterIndexType {} -> True
    ParameterBoolType -> False
    ParameterRealType -> False
    ParameterNatType -> False

parseParameterValue ::
  (MonadExpandResources m) =>
  DeclProvenance ->
  Type Builtin ->
  String ->
  m (Thunk Builtin)
parseParameterValue decl parameterType providedValue = do
  parameterSort <- getParameterType $ Unforced emptyBoundEnv parameterType

  case parameterSort of
    ParameterBoolType -> parseBool decl providedValue
    ParameterRealType -> parseRat decl providedValue
    ParameterNatType -> parseNat decl providedValue
    ParameterIndexType size -> do
      forcedSize <- runFreshNameBoundContextT $ forceThunk size
      case toNatValue forcedSize of
        VNatLiteral n -> parseIndex n decl providedValue
        _ -> do
          -- The format of the value can be checked even if the size is unknown.
          when (maybe True (< 0) (parseInteger providedValue)) $
            throwError [ParameterValueUnparsable decl providedValue IndexType]
          forcedType <- runFreshNameBoundContextT $ forceThunk $ Unforced emptyBoundEnv parameterType
          let gluedType = Glued parameterType (Forced forcedType)
          throwError [ParameterTypeVariableSizeIndex decl gluedType forcedSize]

parseBool :: (MonadResource m) => DeclProvenance -> String -> m (Thunk Builtin)
parseBool decl value = case Text.toLower (Text.strip (pack value)) of
  "true" -> return $ Forced $ IBoolLiteral True
  "false" -> return $ Forced $ IBoolLiteral False
  _ -> throwError [ParameterValueUnparsable decl value BoolType]

parseNat :: (MonadResource m) => DeclProvenance -> String -> m (Thunk Builtin)
parseNat decl value = case parseInteger value of
  Just v
    | v < 0 -> throwError [ParameterValueInvalidNat decl v]
    | v > toInteger (maxBound :: Int) -> throwError [ParameterValueTooLarge decl v]
    | otherwise -> return $ Forced $ INatLiteral $ fromInteger v
  Nothing -> throwError [ParameterValueUnparsable decl value NatType]

parseRat :: (MonadResource m) => DeclProvenance -> String -> m (Thunk Builtin)
parseRat decl value = case parseRational value of
  Just v -> return $ Forced $ IRatLiteral $ Finite v
  Nothing -> throwError [ParameterValueUnparsable decl value RatType]

-- | Parses a rational number, written either as a decimal (e.g. `-1.5` or
-- `2e-3`) or as a fraction (e.g. `8/255`), rejecting any trailing input.
parseRational :: String -> Maybe Rational
parseRational value = case Text.splitOn "/" (Text.strip (pack value)) of
  [number] -> parseDecimal number
  [numerator, denominator] -> do
    n <- parseDecimal (Text.strip numerator)
    d <- parseDecimal (Text.strip denominator)
    if d == 0 then Nothing else Just (n / d)
  _ -> Nothing
  where
    parseDecimal :: Text.Text -> Maybe Rational
    parseDecimal text = case rational text of
      Right (v, rest) | Text.null rest -> Just v
      _ -> Nothing

parseIndex :: (MonadResource m) => Int -> DeclProvenance -> String -> m (Thunk Builtin)
parseIndex n decl value = case parseInteger value of
  Nothing -> throwError [ParameterValueUnparsable decl value IndexType]
  Just v
    | v >= 0 && v < toInteger n -> return $ Forced $ IIndexLiteral (fromInteger v) (Forced $ INatLiteral n)
    | otherwise -> throwError [ParameterValueInvalidIndex decl v n]

-- | Parses an integer written in decimal, with an optional sign, rejecting
-- any trailing input.
parseInteger :: String -> Maybe Integer
parseInteger value = case signed decimal (Text.strip (pack value)) of
  Right (v, rest) | Text.null rest -> Just v
  _ -> Nothing

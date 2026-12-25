{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Vehicle.Compile.Sugar.Core where

import Control.Monad.Except (MonadError)
import Control.Monad.Reader (MonadReader, asks)
import Data.Text (Text, pack, unpack)
import Vehicle.Compile.Error (ParseError, ParseLocation)
import Vehicle.Compile.Prelude (InputOrOutput (..), ModulePath, Provenance, readNat, tkProvenance)
import Vehicle.Data.AST.Expr.Desugared (Expr)
import Vehicle.Data.Real
import Vehicle.Syntax.External.Abs qualified as B
import Vehicle.Syntax.Token (IsToken, Token (..), mkToken, tkSymbol)

type MonadElab m =
  ( MonadError ParseError m,
    MonadReader ParseLocation m
  )

getModule :: (MonadElab m) => m ModulePath
getModule = asks fst

getFile :: (MonadElab m) => m FilePath
getFile = asks snd

mkProvenance :: (MonadElab m, IsToken tk) => tk -> m Provenance
mkProvenance tk = tkProvenance tk <$> getFile

class DesugarableBuiltin builtin where
  elabUnitLiteral :: Provenance -> Expr builtin
  elabBoolLiteral :: Provenance -> Bool -> Expr builtin
  elabNatLiteral :: Provenance -> Int -> Expr builtin
  elabDecimalLiteral :: Provenance -> ExtendedRational -> Expr builtin

-- | The names of the options of declarations.
pattern TypeOption :: Text
pattern TypeOption = "type"

pattern DefinitionOption :: Text
pattern DefinitionOption = "definition"

pattern InferableOption :: Text
pattern InferableOption = "inferable"

pattern DefaultOption :: Text
pattern DefaultOption = "default"

pattern BatchDimensionsOption :: Text
pattern BatchDimensionsOption = "batchDimensions"

pattern EncodingOption :: Text
pattern EncodingOption = "encoding"

pattern DecodingOption :: Text
pattern DecodingOption = "decoding"

-- | The option for the coding of an input or output of a network.
codingOption :: InputOrOutput -> Text
codingOption = \case
  Input -> EncodingOption
  Output -> DecodingOption

pattern SupportsOption :: Text
pattern SupportsOption = "supports"

-- | The keywords of the blocks nested in the declaration of a network.
pattern InputKeyword :: Text
pattern InputKeyword = "input"

pattern OutputKeyword :: Text
pattern OutputKeyword = "output"

readNatLiteral :: B.Natural -> Int
readNatLiteral t = readNat (tkSymbol t)

readBoolLiteral :: B.Boolean -> Bool
readBoolLiteral t = read (unpack $ tkSymbol t)

tokType :: Int -> B.Expr
tokType l = B.Type (mkToken B.TokType ("Type" <> pack (show l)))

instanceAnn = mkToken B.TokAnnotation "@instance"

tokTypeDef = mkToken B.TokTypeDef "type"

tokImport = mkToken B.TokImport "import"

tokArrow = mkToken B.TokArrow "->"

tokIf = mkToken B.TokIf "if"

tokCase = mkToken B.TokCase "case"

tokWildcard = mkToken B.TokWildcard "_"

tokThen = mkToken B.TokThen "then"

tokElse = mkToken B.TokElse "else"

tokLet = mkToken B.TokLet "let"

tokElemOf = mkToken B.TokElemOf ":"

tokLambda = mkToken B.TokLambda "\\"

tokVector = mkToken B.TokVector "Vector"

tokTensor = mkToken B.TokTensor "Tensor"

tokNonCastingTensor = mkToken B.TokNonCastingTensor "NonCastingTensor"

tokUnit = mkToken B.TokUnit "Unit"

tokBool = mkToken B.TokBool "Bool"

tokList = mkToken B.TokList "List"

tokReal = mkToken B.TokReal "Real"

tokNat = mkToken B.TokNat "Nat"

tokIndex = mkToken B.TokIndex "Index"

tokForall = mkToken B.TokForall "forall"

tokExists = mkToken B.TokExists "exists"

tokForeach = mkToken B.TokForeach "foreach"

tokTranspose = mkToken B.TokTranspose "transpose"

tokImpl = mkToken B.TokImpl "=>"

tokAnd = mkToken B.TokAnd "and"

tokOr = mkToken B.TokOr "or"

tokNot = mkToken B.TokNot "not"

tokEq = mkToken B.TokEq "=="

tokNe = mkToken B.TokNe "!="

tokLe = mkToken B.TokLe "<="

tokLt = mkToken B.TokLt "<"

tokGe = mkToken B.TokGe ">="

tokGt = mkToken B.TokGt ">"

compareIndexEq = mkToken B.TokCompareIndexEq "compareIndexEq"

compareIndexNe = mkToken B.TokCompareIndexNe "compareIndexNe"

compareIndexLe = mkToken B.TokCompareIndexLe "compareIndexLe"

compareIndexLt = mkToken B.TokCompareIndexLe "compareIndexLt"

compareIndexGe = mkToken B.TokCompareIndexGe "compareIndexGe"

compareIndexGt = mkToken B.TokCompareIndexGt "compareIndexGt"

compareNatEq = mkToken B.TokCompareNatEq "compareNatEq"

compareNatNe = mkToken B.TokCompareNatNe "compareNatNe"

compareNatLe = mkToken B.TokCompareNatLe "compareNatLe"

compareNatLt = mkToken B.TokCompareNatLt "compareNatLt"

compareNatGe = mkToken B.TokCompareNatGe "compareNatGe"

compareNatGt = mkToken B.TokCompareNatGt "compareNatGt"

compareRatTensorPointwiseEq = mkToken B.TokCompareRatTensorPointwiseEq "compareRatTensorPointwiseEq"

compareRatTensorPointwiseNe = mkToken B.TokCompareRatTensorPointwiseNe "compareRatTensorPointwiseNe"

compareRatTensorPointwiseLe = mkToken B.TokCompareRatTensorPointwiseLe "compareRatTensorPointwiseLe"

compareRatTensorPointwiseLt = mkToken B.TokCompareRatTensorPointwiseLt "compareRatTensorPointwiseLt"

compareRatTensorPointwiseGe = mkToken B.TokCompareRatTensorPointwiseGe "compareRatTensorPointwiseGe"

compareRatTensorPointwisedGt = mkToken B.TokCompareRatTensorPointwiseGt "compareRatTensorPointwiseGt"

compareRatTensorReducedEq = mkToken B.TokCompareRatTensorReducedEq "compareRatTensorReducedEq"

compareRatTensorReducedNe = mkToken B.TokCompareRatTensorReducedNe "compareRatTensorReducedNe"

compareRatTensorReducedLe = mkToken B.TokCompareRatTensorReducedLe "compareRatTensorReducedLe"

compareRatTensorReducedLt = mkToken B.TokCompareRatTensorReducedLt "compareRatTensorReducedLt"

compareRatTensorReducedGe = mkToken B.TokCompareRatTensorReducedGe "compareRatTensorReducedGe"

compareRatTensorReducedGt = mkToken B.TokCompareRatTensorReducedGt "compareRatTensorReducedGt"

tokEqPoint = mkToken B.TokEqPoint "==."

tokNePoint = mkToken B.TokNePoint "!=."

tokLePoint = mkToken B.TokLePoint "<=."

tokLtPoint = mkToken B.TokLtPoint "<."

tokGePoint = mkToken B.TokGePoint ">=."

tokGtPoint = mkToken B.TokGtPoint ">."

tokAdd = mkToken B.TokAdd "+"

tokSub = mkToken B.TokSub "-"

tokMul = mkToken B.TokMul "*"

tokDiv = mkToken B.TokDiv "/"

tokPow = mkToken B.TokPow "^"

tokMin = mkToken B.TokMin "min"

tokMax = mkToken B.TokMax "max"

tokLog = mkToken B.TokLog "log"

tokExp = mkToken B.TokExp "exp"

tokAddNat = mkToken B.TokAddNat "addNat"

tokMulNat = mkToken B.TokAddNat "mulNat"

tokAddRealTensor = mkToken B.TokAddRealTensor "addRealTensor"

tokSubRealTensor = mkToken B.TokSubRealTensor "subRealTensor"

tokMulRealTensor = mkToken B.TokSubRealTensor "mulRealTensor"

tokDivRealTensor = mkToken B.TokSubRealTensor "divRealTensor"

tokSeqOpen = mkToken B.TokSeqOpen "["

tokSeqClose = mkToken B.TokSeqClose "]"

tokUnitLiteral = mkToken B.UnitLit "()"

tokNil = mkToken B.TokNil "nil"

tokCons = mkToken B.TokCons "::"

tokAt = mkToken B.TokAt "!"

tokConst = mkToken B.TokConst "const"

tokAppend = mkToken B.TokAppend "append"

tokMap = mkToken B.TokMap "map"

tokMapTensor = mkToken B.TokMapTensor "mapTensor"

tokQuantifyForallFiniteTensor = mkToken B.TokQuantifyForallFiniteTensor "quantifyForallFiniteTensor"

tokQuantifyExistsFiniteTensor = mkToken B.TokQuantifyExistsFiniteTensor "quantifyExistsFiniteTensor"

tokFold = mkToken B.TokFold "fold"

tokReduceAnd = mkToken B.TokReduceAnd "reduceAnd"

tokReduceOr = mkToken B.TokReduceOr "reduceOr"

tokReduceAdd = mkToken B.TokReduceAdd "reduceAdd"

tokReduceMul = mkToken B.TokReduceMul "reduceMul"

tokReduceMin = mkToken B.TokReduceMin "reduceMin"

tokReduceMax = mkToken B.TokReduceMax "reduceMax"

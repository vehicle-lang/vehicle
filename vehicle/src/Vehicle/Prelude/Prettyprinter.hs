{-# OPTIONS_GHC -Wno-orphans #-}

module Vehicle.Prelude.Prettyprinter
  ( module CommonPrettyprinter,
    module Vehicle.Prelude.Prettyprinter,
  )
where

-- This stuff we re-export

import Data.Bifunctor (Bifunctor (..))
import Data.IntMap (IntMap)
import Data.IntMap qualified as IntMap (toAscList)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet (toAscList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map (toAscList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Version (Version, showVersion)
import Data.Void (Void)
import Numeric (showFFloat)
import Prettyprinter (LayoutOptions (..), PageWidth (..), defaultLayoutOptions, group, layoutPretty, line', surround, unAnnotate)
import Prettyprinter as CommonPrettyprinter
  ( Doc,
    Pretty (..),
    align,
    braces,
    concatWith,
    group,
    hang,
    indent,
    line,
    nest,
    parens,
    softline,
    squotes,
    unAnnotate,
    (<+>),
  )
import Prettyprinter.Internal (Doc (Annotated))
import Prettyprinter.Render.String (renderString)
import Prettyprinter.Render.Text (renderStrict)

-- * Additions to the prettyprinter library

-- | A |Doc| without any annotations
type UnAnnDoc = Doc Void

--------------------------------------------------------------------------------
-- More flexible combinators

-- Redefining some pretty printer primitives to work with `Foldable`.
-- Can remove once https://github.com/quchen/prettyprinter/pull/200 is released.

hsep :: (Foldable t) => t (Doc ann) -> Doc ann
hsep = concatWith (<+>)

vsep :: (Foldable t) => t (Doc ann) -> Doc ann
vsep = concatWith (\x y -> x <> line <> y)

hcat :: (Foldable t) => t (Doc ann) -> Doc ann
hcat = concatWith (<>)

vcat :: (Foldable t) => t (Doc ann) -> Doc ann
vcat = concatWith (\x y -> x <> line' <> y)

commaSep :: (Foldable t) => t (Doc ann) -> Doc ann
commaSep = concatWith (surround ", ")

numberedList :: [Doc ann] -> Doc ann
numberedList elems = vsep (zipWith (\i e -> pretty i <> "." <+> e) [(1 :: Int) ..] elems)

starredList :: [Doc ann] -> Doc ann
starredList elems = vsep (fmap ("*" <+>) elems)

lineIndent :: Doc ann -> Doc ann
lineIndent x = line <> indent 2 x

prettyFlatList :: [Doc ann] -> Doc ann
prettyFlatList xs = "[" <+> commaSep xs <+> "]"

prettyMultiLineList :: [Doc ann] -> Doc ann
prettyMultiLineList xs =
  "["
    <+> group (concatWith (\x y -> x <> line <> "," <+> y) xs)
    <> line
    <> "]"

prettyNonEmptyList :: NonEmpty (Doc ann) -> Doc ann
prettyNonEmptyList xs = case NonEmpty.init xs of
  [] -> NonEmpty.last xs
  ys -> commaSep ys <+> "and" <+> NonEmpty.last xs

-- | Shortens a list by turning [a1, a2, a3, a4, a5] into
-- [a1, a2, ... 2 more ..., a5]
dotDotList :: Int -> [Doc a] -> [Doc a]
dotDotList maxElems xs = do
  let n = length xs
  if n <= maxElems
    then xs
    else do
      let start = take (maxElems - 1) xs
      let middle = "..." <+> pretty (n - maxElems) <+> "more" <+> "..."
      let end = drop (n - 1) xs
      start <> [middle] <> end

--------------------------------------------------------------------------------
-- Useful utility functions

vsep2 :: (Foldable t) => t (Doc ann) -> Doc ann
vsep2 = concatWith (\x y -> x <> line <> line <> y)

docAnn :: Doc ann -> Maybe ann
docAnn (Annotated a _) = Just a
docAnn _ = Nothing

quotePretty :: (Pretty a) => a -> Doc b
quotePretty = squotes . pretty

parensUnless :: Bool -> Doc ann -> Doc ann
parensUnless b d = if b then d else parens d

layoutAsString :: Doc a -> String
layoutAsString = renderString . layoutPretty defaultLayoutOptions

layoutAsText :: Doc a -> Text
layoutAsText = renderStrict . layoutPretty defaultLayoutOptions

layoutAsTextWide :: Doc a -> Text
layoutAsTextWide = renderStrict . layoutPretty wideLayoutOptions

wideLayoutOptions :: LayoutOptions
wideLayoutOptions = LayoutOptions (AvailablePerLine 120 1.0)

--------------------------------------------------------------------------------
-- Pretty printing of datatypes

prettyMap :: (key -> Doc a) -> (value -> Doc a) -> Map key value -> Doc a
prettyMap prettyKey prettyValue = prettyMapEntries . fmap (bimap prettyKey prettyValue) . Map.toAscList

prettyMapEntries :: [(Doc a, Doc a)] -> Doc a
prettyMapEntries entries = prettySetLike entries'
  where
    (keys, values) = unzip entries
    entries' = zipWith (\k v -> k <+> ":=" <+> v) keys values

prettySet :: (value -> Doc b) -> Set value -> Doc b
prettySet prettyValue xs = prettySetLike (prettyValue <$> Set.toList xs)

prettySetLike :: [Doc a] -> Doc a
prettySetLike xs =
  "{"
    <+> concatWith (\x y -> x <> line <> ";" <+> y) xs
    <> line
    <> "}"

prettyRecordValueEntries :: [(Doc a, Doc a)] -> Doc a
prettyRecordValueEntries entries = prettyRecordValue entries'
  where
    (keys, values) = unzip entries
    entries' = zipWith (\k v -> k <+> "=" <+> v) keys values

prettyRecordValue :: [Doc a] -> Doc a
prettyRecordValue xs =
  "{"
    <+> concatWith (\x y -> x <> line <> "," <+> y) xs
    <> line
    <> "}"

prettyRationalAsFloat :: Rational -> Doc a
prettyRationalAsFloat p = do
  let f = realToFrac p :: Double
  pretty $ showFFloat Nothing f ""

instance Pretty Rational where
  pretty p = pretty (fromRational p :: Double)

instance Pretty IntSet where
  pretty m = pretty (IntSet.toAscList m)

instance (Pretty a) => Pretty (IntMap a) where
  pretty = prettyMapEntries . fmap (bimap pretty pretty) . IntMap.toAscList

instance Pretty Version where
  pretty = pretty . showVersion

instance (Pretty a, Pretty b) => Pretty (Either a b) where
  pretty = \case
    Left x -> pretty x
    Right x -> pretty x

pluraliseNonStandard :: (Foldable f) => f b -> Doc a -> Doc a -> Doc a
pluraliseNonStandard objects singular pluralSuffix
  | length objects == 1 = "1" <+> singular
  | otherwise = pretty (length objects) <+> singular <> pluralSuffix

pluralise :: (Foldable f) => f b -> Doc a -> Doc a
pluralise objects singular = pluraliseNonStandard objects singular "s"

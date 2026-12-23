{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What a store derivation says, as its .drv file writes it, as far as
-- licensure reads one: enough to tell what NixOS made of its modules from
-- what was built of a source.
module Licensure.Derivation
  ( Term (..),
    parseTerm,
    Derivation (..),
    Fixedness (..),
    Unpacking (..),
    derivationFrom,
    generatedOutputs,
    isGenerated,
  )
where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.Char (isAlpha, isAlphaNum)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Manifest (StorePath (..))

-- | A term of the ATerm that a .drv file is written in.
data Term
  = TermString !Text
  | TermList ![Term]
  | TermTuple ![Term]
  | TermApplication !Text ![Term]
  deriving (Show, Eq)

-- | The one term a whole text is, if it is one.
parseTerm :: Text -> Maybe Term
parseTerm text = case term text of
  Just (parsed, rest) | Text.null (Text.strip rest) -> Just parsed
  _ -> Nothing

-- | A term at the start of a text, and what follows it.
term :: Text -> Maybe (Term, Text)
term text = case Text.uncons text of
  Just ('"', rest) -> stringFrom rest
  Just ('[', rest) -> first TermList <$> itemsUntil ']' rest
  Just ('(', rest) -> first TermTuple <$> itemsUntil ')' rest
  Just (initial, _)
    | isAlpha initial ->
        let (name, rest) = Text.span isAlphaNum text
         in case Text.uncons rest of
              Just ('(', arguments) -> first (TermApplication name) <$> itemsUntil ')' arguments
              _ -> Nothing
  _ -> Nothing

-- | The terms, separated by commas, up to the character that closes them,
-- and what follows that.
itemsUntil :: Char -> Text -> Maybe ([Term], Text)
itemsUntil close text =
  let more :: Text -> Maybe ([Term], Text)
      more rest = do
        (item, after) <- term rest
        case Text.uncons after of
          Just (',', next) -> first (item :) <$> more next
          Just (character, end) | character == close -> Just ([item], end)
          _ -> Nothing
   in case Text.uncons text of
        Just (character, rest) | character == close -> Just ([], rest)
        _ -> more text

-- | The rest of a string after its opening quote, with its escapes undone.
stringFrom :: Text -> Maybe (Term, Text)
stringFrom text = first (TermString . Text.concat) <$> stringPieces text

-- | The pieces of the rest of a string after its opening quote, with its
-- escapes undone, in order.
stringPieces :: Text -> Maybe ([Text], Text)
stringPieces text =
  let (chunk, rest) = Text.break (\character -> character == '"' || character == '\\') text
   in case Text.uncons rest of
        Just ('"', after) -> Just ([chunk], after)
        Just ('\\', escaped) -> case Text.uncons escaped of
          Just (character, after) ->
            let unescaped = case character of
                  'n' -> "\n"
                  't' -> "\t"
                  'r' -> "\r"
                  _ -> Text.singleton character
             in first ([chunk, unescaped] ++) <$> stringPieces after
          Nothing -> Nothing
        _ -> Nothing

-- | Whether a derivation is fixed-output, as one that fetches something is.
data Fixedness
  = FixednessFixed
  | FixednessFloating
  deriving (Show, Eq)

-- | Whether a derivation unpacks a source of its own in stdenv's unpack
-- phase, as a package built of a source does.
data Unpacking
  = UnpackingSource
  | UnpackingNone
  deriving (Show, Eq)

data Derivation = Derivation
  { derivationOutputs :: ![StorePath],
    derivationFixedness :: !Fixedness,
    -- | The derivations it is built with, by the path of each.
    derivationInputs :: ![StorePath],
    -- | The files it is built with that no derivation builds, such as those
    -- of the source of NixOS, by the path of each.
    derivationSources :: ![StorePath],
    derivationUnpacking :: !Unpacking
  }
  deriving (Show, Eq)

-- | Whether a derivation with the given arguments of its builder and
-- environment unpacks a source of its own: whether stdenv's generic builder
-- builds it, which runs the phases, and it has a src or srcs, and neither a
-- buildCommand, which replaces the phases, nor dontUnpack.
-- A derivation with structured attributes keeps them in JSON in one variable.
-- [ref:UnpacksSource]
unpackingOf :: [Text] -> [(Text, Text)] -> Unpacking
unpackingOf arguments environment =
  let variables = Map.fromList environment
      genericBuilder = case NE.nonEmpty arguments of
        Just nonEmptyArguments -> "-default-builder.sh" `Text.isSuffixOf` NE.last nonEmptyArguments
        Nothing -> False
      structured :: Maybe JSON.Object
      structured = Map.lookup "__json" variables >>= JSON.decodeStrict . TE.encodeUtf8
      valueIsSet :: JSON.Value -> Bool
      valueIsSet = \case
        JSON.Null -> False
        JSON.Bool set -> set
        JSON.String value -> not (Text.null value)
        JSON.Array values -> not (null values)
        JSON.Object _ -> True
        JSON.Number _ -> True
      isSet :: Text -> Bool
      isSet name = case structured of
        Just attributes -> maybe False valueIsSet (KeyMap.lookup (Key.fromText name) attributes)
        Nothing -> maybe False (not . Text.null) (Map.lookup name variables)
   in if genericBuilder && (isSet "src" || isSet "srcs") && not (isSet "dontUnpack") && not (isSet "buildCommand")
        then UnpackingSource
        else UnpackingNone

-- | The derivation a .drv file's term says, if it is one.
derivationFrom :: Term -> Maybe Derivation
derivationFrom =
  let output :: Term -> Maybe (StorePath, Fixedness)
      output = \case
        TermTuple (TermString _ : TermString path : TermString _ : TermString hash : _) -> Just (StorePath path, if Text.null hash then FixednessFloating else FixednessFixed)
        -- [allow:HsNoCatchAllOwnSum] Any other term is no output.
        _ -> Nothing
      input :: Term -> Maybe StorePath
      input = \case
        TermTuple (TermString path : _) -> Just (StorePath path)
        -- [allow:HsNoCatchAllOwnSum] Any other term is no input.
        _ -> Nothing
      source :: Term -> Maybe StorePath
      source = \case
        TermString path -> Just (StorePath path)
        -- [allow:HsNoCatchAllOwnSum] Any other term is no file.
        _ -> Nothing
      argument :: Term -> Maybe Text
      argument = \case
        TermString text -> Just text
        -- [allow:HsNoCatchAllOwnSum] Any other term is no argument.
        _ -> Nothing
      variable :: Term -> Maybe (Text, Text)
      variable = \case
        TermTuple [TermString name, TermString value] -> Just (name, value)
        -- [allow:HsNoCatchAllOwnSum] Any other term is no variable.
        _ -> Nothing
   in \case
        TermApplication "Derive" [TermList outputs, TermList inputs, TermList sources, _, _, TermList builderArguments, TermList environment] -> do
          outputPaths <- traverse output outputs
          inputPaths <- traverse input inputs
          sourcePaths <- traverse source sources
          arguments <- traverse argument builderArguments
          variables <- traverse variable environment
          pure
            Derivation
              { derivationOutputs = map fst outputPaths,
                derivationFixedness = if FixednessFixed `elem` map snd outputPaths then FixednessFixed else FixednessFloating,
                derivationInputs = inputPaths,
                derivationSources = sourcePaths,
                derivationUnpacking = unpackingOf arguments variables
              }
        -- [allow:HsNoCatchAllOwnSum] Any other term is no derivation.
        _ -> Nothing

-- | The outputs of what NixOS made of its modules, rather than built of a
-- source, and the files of its own it made them of, among the derivations
-- given by the path of each, from some of them: each that is made of
-- modules, and what it is made of that is the same, through any number of
-- such derivations, but not through a package.
generatedOutputs :: Map StorePath Derivation -> [StorePath] -> [StorePath]
generatedOutputs derivations roots =
  let go :: Set StorePath -> [StorePath] -> [StorePath]
      go seen = \case
        [] -> []
        path : rest
          | Set.member path seen -> go seen rest
          | otherwise -> case Map.lookup path derivations of
              Just derivation
                | isGenerated derivations derivation ->
                    derivationOutputs derivation ++ derivationSources derivation ++ go (Set.insert path seen) (derivationInputs derivation ++ rest)
              _ -> go seen rest
   in go Set.empty roots

-- | [tag:MadeOfModules] Whether a derivation is something NixOS made of its
-- modules, rather than a package built of a source: whether it unpacks no
-- source of its own and fetches nothing, itself or as a derivation it is
-- built with directly, given the derivations it is built with, where one
-- licensure cannot read is taken to fetch something.
-- A package built of a source that is a local path or a flake input fetches
-- nothing, so only its unpacking tells it apart.
-- nix/nixos.nix decides the same as it evaluates, but also takes a
-- derivation that says what license it is under to be a package.
-- A .drv file does not record that, so here a package that fetches and
-- unpacks nothing, such as one written out by its derivation, counts as made
-- of modules.
-- Keep the two in step otherwise.
isGenerated :: Map StorePath Derivation -> Derivation -> Bool
isGenerated derivations derivation =
  let fixedOf :: StorePath -> Fixedness
      fixedOf path = maybe FixednessFixed derivationFixedness (Map.lookup path derivations)
   in derivationUnpacking derivation == UnpackingNone
        && derivationFixedness derivation == FixednessFloating
        && all ((== FixednessFloating) . fixedOf) (derivationInputs derivation)

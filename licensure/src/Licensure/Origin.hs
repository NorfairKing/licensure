{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where a source can be fetched from that is the output of a derivation
-- that fetched it, or a directory of that output, by what the derivation's
-- .drv file says, as a flake's pure evaluation cannot read that file.
-- A package of a repository that holds several is built from such a
-- directory, which nothing of its own leads to the fetch of.
module Licensure.Origin
  ( Fetchers (..),
    originWithin,
    Fetch (..),
    fetchFrom,
    fetchOrigin,
    sriHash,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as JSON
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import Data.Foldable (toList)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure.Derivation (Term (..))
import Licensure.Manifest (StorePath (..), Within (..))
import Licensure.Source
import Licensure.Store.SourcePath (SourcePath (..), parseSourcePath)

-- | What licensure knows of how nixpkgs fetches what it fetches, by which it
-- tells where that can be fetched from.
data Fetchers = Fetchers
  { -- | The URLs of every mirror that a mirror:// URL can name, by the name
    -- it names it by, as fetchurl knows them.
    fetchersMirrors :: !(Map Text [SourceUrl]),
    -- | The shell script fetchpatch runs on every patch it fetches, which
    -- normalises it, but changes nothing it applies.
    fetchersPatchNormalisation :: !Text
  }

-- | Where a source can be fetched from, given how nixpkgs fetches, its store
-- path, the output of a derivation it is said to be, or be a directory of,
-- and the term of that derivation's .drv file: where what the derivation
-- fetched can be, from that directory, if the source is in that output and
-- the derivation says where it fetched it from.
originWithin :: Fetchers -> StorePath -> Within -> Term -> Maybe SourceOrigin
originWithin fetchers (StorePath source) within term = do
  fetch <- fetchFrom term
  (StorePath output, fixed) <- Map.lookup (withinOutput within) (fetchOutputs fetch)
  -- Only what a fixed-output derivation makes is what it fetched, as a
  -- derivation that is not, such as what applyPatches makes, can say what its
  -- src says of where that was fetched from.
  hash <- fixed
  subpath <-
    if source == output
      then Just Nothing
      else case Text.stripPrefix (Text.snoc output '/') source of
        Nothing -> Nothing
        Just inside -> case Text.dropWhileEnd (== '/') inside of
          "" -> Just Nothing
          directory -> case parseSourcePath directory of
            Left _ -> Nothing
            Right path -> Just (Just path)
  origin <- fetchOrigin fetchers (fetchAttributes fetch) hash
  pure $ case origin of
    SourceOriginFetched fetched -> SourceOriginFetched fetched {fetchedSubpath = subpathWithin (fetchedSubpath fetched) subpath}
    SourceOriginGit checkout -> SourceOriginGit checkout {gitCheckoutSubpath = subpathWithin (gitCheckoutSubpath checkout) subpath}
    SourceOriginNixpkgs file -> SourceOriginNixpkgs file
    SourceOriginEdits diff -> SourceOriginEdits diff

-- | A directory inside what was fetched, if not all of it, given the
-- directory of it that a derivation fetched, if not all of it, and the
-- directory inside that.
subpathWithin :: Maybe SourcePath -> Maybe SourcePath -> Maybe SourcePath
subpathWithin fetched within = case (fetched, within) of
  (Just (SourcePath outer), Just (SourcePath inner)) -> Just (SourcePath (Text.concat [outer, "/", inner]))
  (Just outer, Nothing) -> Just outer
  (Nothing, inner) -> inner

-- | What a .drv file says of a derivation, as far as where what it fetched
-- can be fetched from goes.
data Fetch = Fetch
  { -- | The path of each output, and its hash in SRI form where it is fixed,
    -- by the name of the output.
    fetchOutputs :: !(Map Text (StorePath, Maybe SourceHash)),
    -- | The attributes the derivation was given: its environment, or, where
    -- they are structured, as fetchurl's are, the JSON the environment holds
    -- of them.
    fetchAttributes :: !(Map Text JSON.Value)
  }
  deriving (Show, Eq)

-- | What the term of a .drv file says of a derivation, if it is one.
fetchFrom :: Term -> Maybe Fetch
fetchFrom = \case
  TermApplication "Derive" [TermList outputs, _, _, _, _, _, TermList environment] -> do
    named <- traverse outputOf outputs
    variables <- Map.fromList <$> traverse variableOf environment
    attributes <- case Map.lookup "__json" variables of
      Just json -> JSON.decodeStrict (TE.encodeUtf8 json)
      -- A list reaches the builder as its elements separated by spaces.
      Nothing -> Just (Map.mapWithKey (\name value -> if name `elem` ["urls", "sparseCheckout"] then JSON.toJSON (Text.words value) else JSON.String value) variables)
    pure
      Fetch
        { fetchOutputs = Map.fromList named,
          fetchAttributes = attributes
        }
  -- [allow:HsNoCatchAllOwnSum] Any other term is no derivation.
  _ -> Nothing

outputOf :: Term -> Maybe (Text, (StorePath, Maybe SourceHash))
outputOf = \case
  TermTuple [TermString name, TermString path, TermString algorithm, TermString hash] -> Just (name, (StorePath path, sriHash algorithm hash))
  -- [allow:HsNoCatchAllOwnSum] Any other term is no output.
  _ -> Nothing

variableOf :: Term -> Maybe (Text, Text)
variableOf = \case
  TermTuple [TermString name, TermString value] -> Just (name, value)
  -- [allow:HsNoCatchAllOwnSum] Any other term is no variable.
  _ -> Nothing

-- | The SRI form of the hash a .drv file gives a fixed output, by its
-- algorithm, after how its output is hashed, such as r: for recursively,
-- and its hexadecimal digits, if it has one.
sriHash :: Text -> Text -> Maybe SourceHash
sriHash algorithm hex =
  case Base16.decode (TE.encodeUtf8 hex) of
    Right digest
      | not (Text.null hex) ->
          Just (SourceHash (Text.concat [Text.takeWhileEnd (/= ':') algorithm, "-", TE.decodeUtf8Lenient (Base64.encode digest)]))
    _ -> Nothing

-- [check:tag FetchOrigin] nix/origins.nix tells where what a derivation
-- fetched can be fetched from by the same attributes, as it evaluates, so
-- keep the two in step.

-- | Where what a derivation fetched can be fetched from, given how nixpkgs
-- fetches, by the attributes it was given and the hash it fixes its output
-- to, if they say.
fetchOrigin :: Fetchers -> Map Text JSON.Value -> SourceHash -> Maybe SourceOrigin
fetchOrigin fetchers attributes hash =
  let text :: Text -> Maybe Text
      text name = case Map.lookup name attributes of
        Just (JSON.String value) | not (Text.null value) -> Just value
        _ -> Nothing
      list :: Text -> [Text]
      list name = case Map.lookup name attributes of
        Just (JSON.Array values) -> [value | JSON.String value <- toList values]
        _ -> []
      -- fetchgit checks out only the directory its rootDir names, so its
      -- hash is that directory's alone, and only what its sparseCheckout
      -- names, which is that directory unless it says otherwise, where its
      -- hash is of no directory of the repository.
      rootDir = text "rootDir"
      rootPath :: Text -> Maybe SourcePath
      rootPath directory = case parseSourcePath (Text.dropWhileEnd (== '/') directory) of
        Left _ -> Nothing
        Right path -> Just path
      checkout :: Text -> Text -> Maybe SourceOrigin
      checkout repository revision = do
        subpath <- traverse rootPath rootDir
        if list "sparseCheckout" `elem` [[], toList rootDir]
          then
            Just
              ( SourceOriginGit
                  GitCheckout
                    { gitCheckoutRepository = SourceUrl repository,
                      gitCheckoutRevision = Revision revision,
                      gitCheckoutHash = case subpath of
                        Nothing -> Just hash
                        Just _ -> Nothing,
                      gitCheckoutSubpath = subpath
                    }
              )
          else Nothing
      -- What fetchurl ran on what it fetched, which its hash is of, where
      -- that is more than fetchpatch's normalising, which changes nothing a
      -- patch applies, such as reversing it.
      -- fetchzip downloads what it fetches beside its output and unpacks it
      -- there, which is what its hash is of, as a licenses page says.
      downloadedToTemp = Map.lookup "downloadToTemp" attributes `elem` [Just (JSON.Bool True), Just (JSON.String "1")]
      postFetch = case text "postFetch" of
        Just script | not downloadedToTemp, script /= fetchersPatchNormalisation fetchers -> Just script
        _ -> Nothing
   in case (text "gitRepoUrl", text "rev" <|> text "tag", Map.member "leaveDotGit" attributes, text "url") of
        -- fetchFromGitHub and its like fetch an archive of a revision, but
        -- say which repository and revision that is too, which outlive the
        -- archive.
        (Just repository, Just revision, _, _) -> checkout repository revision
        -- fetchgit, by the arguments that only it takes.
        (_, _, True, Just repository) | Just revision <- text "rev" -> checkout repository revision
        _ -> case NE.nonEmpty (concatMap (resolved (fetchersMirrors fetchers)) (list "urls")) of
          Just resolvedUrls ->
            Just
              ( SourceOriginFetched
                  Fetched
                    { fetchedUrls = resolvedUrls,
                      fetchedHash = Just hash,
                      fetchedSubpath = Nothing,
                      fetchedPostFetch = postFetch
                    }
              )
          Nothing -> Nothing

-- | The URLs fetchurl tries for one it is given: a mirror:// URL as every
-- mirror it names, or as it is where licensure knows no mirror by that name.
-- Each mirror ends in a slash, so it takes the place of the name and the
-- slash after it.
resolved :: Map Text [SourceUrl] -> Text -> [SourceUrl]
resolved mirrors url =
  case Text.stripPrefix "mirror://" url of
    Just mirrored
      | (name, rest) <- Text.breakOn "/" mirrored,
        "/" `Text.isPrefixOf` rest,
        Just (first : others) <- Map.lookup name mirrors ->
          map (\(SourceUrl mirror) -> SourceUrl (Text.concat [mirror, Text.drop 1 rest])) (first : others)
    _ -> [SourceUrl url]

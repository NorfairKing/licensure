{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Where the sources a part is built from can be fetched, which is what a
-- licenses page points at for a part that owes its source, rather than
-- carrying those sources itself.
module Licensure.Source
  ( Source (..),
    SourceName (..),
    SourceOrigin (..),
    Fetched (..),
    GitCheckout (..),
    NixpkgsFile (..),
    SourceUrl (..),
    SourceHash (..),
    Revision (..),
  )
where

import Autodocodec
import Data.List.NonEmpty (NonEmpty)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Licensure.Store.SourcePath (SourcePath)

-- | A source a part is built from, or a patch applied to it, with where it
-- can be fetched from, without which a licenses page could not point at it.
data Source = Source
  { sourceName :: !SourceName,
    sourceOrigin :: !SourceOrigin
  }
  deriving (Show, Eq, Generic)

instance Validity Source

instance HasCodec Source where
  codec = sourceCodec

-- [check:ref GoldenLicensesJson]
{-# ANN sourceCodec ("DisableMutations" :: String) #-}
sourceCodec :: JSONCodec Source
sourceCodec =
  object "Source" $
    Source
      <$> requiredField "name" "Its name, as Nix names it" .= sourceName
      <*> requiredField "origin" "Where it can be fetched from" .= sourceOrigin

-- | The name Nix gives a source: the name of its store path, after the hash,
-- followed by the path inside it where the source is a directory of it.
-- It is a name to recognise the source by, and not where to fetch it from.
newtype SourceName = SourceName {unSourceName :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity SourceName

instance HasCodec SourceName where
  codec = dimapCodec SourceName unSourceName codec

instance IsString SourceName where
  fromString = SourceName . Text.pack

-- | Where a source can be fetched from, as nixpkgs fetched it, or how the
-- build made it, where no one else has it.
data SourceOrigin
  = -- | A file or archive at any of some URLs, as fetchurl fetches one,
    -- such as a release tarball or a patch fetched with fetchpatch.
    SourceOriginFetched !Fetched
  | -- | A revision of a git repository, as fetchgit, or fetchFromGitHub and
    -- its like, fetch one.
    SourceOriginGit !GitCheckout
  | -- | A file of nixpkgs itself, such as a patch it keeps beside the
    -- expression of a package.
    SourceOriginNixpkgs !NixpkgsFile
  | -- | Edits its build made to its source without a patch, which no one else
    -- has, so they are given here, as a unified diff of each file edited,
    -- with the hashes of the store paths in it replaced by e's.
    SourceOriginEdits !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity SourceOrigin

instance HasCodec SourceOrigin where
  codec = sourceOriginCodec

-- | Each kind of origin is an object with a single key that names the kind.
-- [check:ref GoldenLicensesJson]
-- [check:ref ManifestFormat]
{-# ANN sourceOriginCodec ("DisableMutations" :: String) #-}
sourceOriginCodec :: JSONCodec SourceOrigin
sourceOriginCodec =
  let toEither :: SourceOrigin -> Either Fetched (Either GitCheckout (Either NixpkgsFile Text))
      toEither = \case
        SourceOriginFetched fetched -> Left fetched
        SourceOriginGit checkout -> Right (Left checkout)
        SourceOriginNixpkgs file -> Right (Right (Left file))
        SourceOriginEdits diff -> Right (Right (Right diff))
      fromEither :: Either Fetched (Either GitCheckout (Either NixpkgsFile Text)) -> SourceOrigin
      fromEither = \case
        Left fetched -> SourceOriginFetched fetched
        Right (Left checkout) -> SourceOriginGit checkout
        Right (Right (Left file)) -> SourceOriginNixpkgs file
        Right (Right (Right diff)) -> SourceOriginEdits diff
   in dimapCodec fromEither toEither $
        disjointEitherCodec (object "FetchedOrigin" (requiredField "fetched" "Fetched from URLs")) $
          disjointEitherCodec (object "GitOrigin" (requiredField "git" "A revision of a git repository")) $
            disjointEitherCodec
              (object "NixpkgsOrigin" (requiredField "nixpkgs" "A file of nixpkgs"))
              (object "EditsOrigin" (requiredField "edits" "Edits the build made without a patch, as a unified diff"))

data Fetched = Fetched
  { -- | Every URL it can be fetched from, of which any will do, as fetchurl
    -- tries them in turn, with every mirror a mirror:// URL names.
    fetchedUrls :: !(NonEmpty SourceUrl),
    -- | What nixpkgs fixes it to once fetched, by which anyone can tell it is
    -- the source: the hash of the file as fetched, or, where nixpkgs unpacks
    -- or normalises what it fetches, as fetchzip and fetchpatch do, that of
    -- what that makes of it.
    fetchedHash :: !(Maybe SourceHash),
    -- | The directory inside what is fetched, as nixpkgs unpacks it, that is
    -- the source, where the source is not all of it, as a package of a
    -- repository that holds several is built from its directory there.
    -- fetchzip, and fetchFromGitHub with it, unpack an archive without the
    -- one directory that holds everything in it.
    fetchedSubpath :: !(Maybe SourcePath),
    -- | The shell script nixpkgs ran on what it fetched before it fixed its
    -- hash, where that is more than fetchpatch's normalising of a patch,
    -- such as fetchpatch's reversing it or leaving out some of its files, so
    -- that what is fetched is the source only once that script has run.
    fetchedPostFetch :: !(Maybe Text)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity Fetched

instance HasCodec Fetched where
  codec = fetchedCodec

-- [check:ref GoldenLicensesJson]
-- [check:ref ManifestFormat]
{-# ANN fetchedCodec ("DisableMutations" :: String) #-}
fetchedCodec :: JSONCodec Fetched
fetchedCodec =
  object "Fetched" $
    Fetched
      <$> requiredField "urls" "Every URL it can be fetched from" .= fetchedUrls
      <*> optionalFieldOrNull "hash" "What it hashes to once fetched" .= fetchedHash
      <*> optionalFieldOrNull "subpath" "The directory inside it, as nixpkgs unpacks it, that is the source, where that is not all of it" .= fetchedSubpath
      <*> optionalFieldOrNull "postFetch" "The shell script nixpkgs ran on it before it fixed its hash, where that is more than normalising a patch" .= fetchedPostFetch

data GitCheckout = GitCheckout
  { gitCheckoutRepository :: !SourceUrl,
    -- | A commit, or a tag or other ref that names one.
    gitCheckoutRevision :: !Revision,
    -- | What the files of that revision hash to, as nixpkgs fetched them,
    -- where it fetched all of them.
    gitCheckoutHash :: !(Maybe SourceHash),
    -- | The directory inside the files of that revision that is the source,
    -- where the source is not all of them.
    gitCheckoutSubpath :: !(Maybe SourcePath)
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity GitCheckout

instance HasCodec GitCheckout where
  codec = gitCheckoutCodec

-- [check:ref GoldenLicensesJson]
-- [check:ref ManifestFormat]
{-# ANN gitCheckoutCodec ("DisableMutations" :: String) #-}
gitCheckoutCodec :: JSONCodec GitCheckout
gitCheckoutCodec =
  object "GitCheckout" $
    GitCheckout
      <$> requiredField "repository" "The URL of the repository" .= gitCheckoutRepository
      <*> requiredField "revision" "The revision" .= gitCheckoutRevision
      <*> optionalFieldOrNull "hash" "What the files of that revision hash to" .= gitCheckoutHash
      <*> optionalFieldOrNull "subpath" "The directory inside them that is the source, where that is not all of them" .= gitCheckoutSubpath

data NixpkgsFile = NixpkgsFile
  { -- | The revision of nixpkgs that holds it.
    nixpkgsFileRevision :: !Revision,
    -- | Its path from the root of nixpkgs.
    nixpkgsFilePath :: !Text
  }
  deriving (Show, Eq, Ord, Generic)

instance Validity NixpkgsFile

instance HasCodec NixpkgsFile where
  codec = nixpkgsFileCodec

-- [check:ref GoldenLicensesJson]
-- [check:ref ManifestFormat]
{-# ANN nixpkgsFileCodec ("DisableMutations" :: String) #-}
nixpkgsFileCodec :: JSONCodec NixpkgsFile
nixpkgsFileCodec =
  object "NixpkgsFile" $
    NixpkgsFile
      <$> requiredField "revision" "The revision of nixpkgs that holds it" .= nixpkgsFileRevision
      <*> requiredField "path" "Its path from the root of nixpkgs" .= nixpkgsFilePath

newtype SourceUrl = SourceUrl {unSourceUrl :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity SourceUrl

instance HasCodec SourceUrl where
  codec = dimapCodec SourceUrl unSourceUrl codec

-- | A hash as Nix writes one in SRI form, such as sha256-..., of a file as
-- fetched, or of the serialisation Nix makes of a directory.
newtype SourceHash = SourceHash {unSourceHash :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity SourceHash

instance HasCodec SourceHash where
  codec = dimapCodec SourceHash unSourceHash codec

-- | A revision of a git repository, as a commit, or as a tag or other ref.
newtype Revision = Revision {unRevision :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity Revision

instance HasCodec Revision where
  codec = dimapCodec Revision unRevision codec

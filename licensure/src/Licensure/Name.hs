{-# LANGUAGE DeriveGeneric #-}

-- | The names licensure refers to things by, each of its own type so that one
-- cannot be passed where another is meant.
-- Each is written as the text it wraps.
-- Each can be written as a string literal, which is how tests and fixtures
-- name things.
module Licensure.Name
  ( PartName (..),
    Version (..),
    PackageKey (..),
    ActName (..),
    AudienceName (..),
    textKeysCodec,
  )
where

import Autodocodec
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | The name of a part, as nixpkgs names its package, or as an extra part or
-- a boot library is named.
newtype PartName = PartName {unPartName :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity PartName

instance HasCodec PartName where
  codec = dimapCodec PartName unPartName codec

instance IsString PartName where
  fromString = PartName . Text.pack

-- | The version of a part, kept as the text it is given as rather than parsed.
newtype Version = Version {unVersion :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity Version

instance HasCodec Version where
  codec = dimapCodec Version unVersion codec

instance IsString Version where
  fromString = Version . Text.pack

-- | A key unique among packages, by which other packages name it: its
-- derivation, for a package nixpkgs builds.
newtype PackageKey = PackageKey {unPackageKey :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity PackageKey

instance HasCodec PackageKey where
  codec = dimapCodec PackageKey unPackageKey codec

instance IsString PackageKey where
  fromString = PackageKey . Text.pack

-- | The name the user gives an act.
newtype ActName = ActName {unActName :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity ActName

instance HasCodec ActName where
  codec = dimapCodec ActName unActName codec

instance IsString ActName where
  fromString = ActName . Text.pack

-- | The name the user gives an audience.
newtype AudienceName = AudienceName {unAudienceName :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity AudienceName

instance HasCodec AudienceName where
  codec = dimapCodec AudienceName unAudienceName codec

instance IsString AudienceName where
  fromString = AudienceName . Text.pack

-- | A codec of a map whose keys are written as the text they wrap, given how
-- to wrap and unwrap that text.
-- Wrapping must keep the order of the text, as a newtype that derives its
-- order does, because the map is not sorted again.
textKeysCodec :: (Text -> k) -> (k -> Text) -> JSONCodec (Map Text v) -> JSONCodec (Map k v)
textKeysCodec wrap unwrap = dimapCodec (Map.mapKeysMonotonic wrap) (Map.mapKeysMonotonic unwrap)

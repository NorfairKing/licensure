{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | What the dynamic loader reads of an ELF file.
module Licensure.Store.Elf
  ( ElfObject (..),
    ElfTarget (..),
    ElfClass (..),
    parseElfClass,
    renderElfClass,
    ElfMachine (..),
    ElfReadError (..),
  )
where

import Data.Text (Text)
import Data.Validity
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | What the dynamic loader reads of an ELF file, with its search paths as
-- they are written, which can name $ORIGIN and directories that do not exist.
data ElfObject = ElfObject
  { elfObjectTarget :: !ElfTarget,
    elfObjectNeeded :: ![Text],
    elfObjectRunpath :: !Text,
    elfObjectRpath :: !Text,
    elfObjectSoname :: !(Maybe Text),
    elfObjectInterpreter :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity ElfObject

-- | What an ELF file is built for, as readelf names it.
-- The loader passes over a library built for other than what it loads into,
-- such as a 32-bit one in a directory searched before a 64-bit one, and
-- searches on.
data ElfTarget = ElfTarget
  { elfTargetClass :: !ElfClass,
    elfTargetMachine :: !ElfMachine
  }
  deriving (Show, Eq, Generic)

instance Validity ElfTarget

-- | Whether an ELF file is 32-bit or 64-bit.
data ElfClass
  = ElfClass32
  | ElfClass64
  | -- | Neither, as readelf writes it, such as none for a file that says no
    -- class, which still differs from both and from other such files.
    ElfClassOther !Text
  deriving (Show, Eq, Generic)

instance Validity ElfClass where
  validate = validateElfClass

-- Its one field is a Text, which nothing outside the text library can make
-- invalid, so no test can make genericValidate fail here, and its mutants are
-- equivalent.
{-# ANN validateElfClass ("DisableMutations" :: String) #-}
validateElfClass :: ElfClass -> Validation
validateElfClass elfClass =
  mconcat
    [ genericValidate elfClass,
      validateAsReadelfWrites elfClass
    ]

validateAsReadelfWrites :: ElfClass -> Validation
validateAsReadelfWrites elfClass =
  declare "It is what readelf writes of it" $ parseElfClass (renderElfClass elfClass) == elfClass

-- | The class of an ELF file, from what readelf writes of it.
parseElfClass :: Text -> ElfClass
parseElfClass = \case
  "ELF32" -> ElfClass32
  "ELF64" -> ElfClass64
  other -> ElfClassOther other

-- | The class of an ELF file, as readelf writes it.
renderElfClass :: ElfClass -> Text
renderElfClass = \case
  ElfClass32 -> "ELF32"
  ElfClass64 -> "ELF64"
  ElfClassOther other -> other

-- | The machine an ELF file is built for, as readelf names it.
-- The loader only tells machines apart, and readelf knows hundreds, so it is
-- kept as named rather than parsed.
newtype ElfMachine = ElfMachine {unElfMachine :: Text}
  deriving (Show, Eq, Generic)

instance Validity ElfMachine

-- | Why what the dynamic loader reads of an ELF file could not be read.
data ElfReadError
  = -- | What readelf said, failing on its dynamic section.
    ElfReadErrorDynamicSection !Text
  | -- | What readelf said, failing on its file header or program headers.
    ElfReadErrorProgramHeaders !Text
  deriving (Show, Eq, Ord, Generic)

instance Validity ElfReadError

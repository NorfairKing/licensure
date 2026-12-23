{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

-- | A record of how nixpkgs changes what it builds, as licensure reads it.
module Licensure.Records
  ( Record (..),
    ChangedFile (..),
    ContentsChange (..),
    ModeChange (..),
    Executable (..),
    writeRecord,
    readRecord,
  )
where

import Autodocodec
import Control.Monad (forM, forM_)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Lazy as LB
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Validity (Validation, Validity (..), declare, genericValidate)
import Data.Validity.Text ()
import GHC.Generics (Generic)
import Path
import Path.IO (ensureDir)

-- | The contents of a record's changes.json.
-- The record also holds the diff of its n-th file in diffs/n, counting from 0.
data Record = Record
  { -- | The names of the patches applied, or Nothing when it is not known
    -- which patches changed these files.
    recordPatches :: !(Maybe [Text]),
    -- | The files that differ.
    recordFiles :: ![ChangedFile],
    -- | The files that hooks rather than patches changed, or Nothing when
    -- hooks cannot be told apart from patches.
    recordEditedFiles :: !(Maybe [Text]),
    -- | The directory inside the source that the build builds, where that is
    -- not the root of the source; the files are named from that root.
    recordSourceSubdir :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)

instance Validity Record

-- [check:ref ChangesRecordFormat]
instance HasCodec Record where
  codec =
    object "ChangesRecord" $
      Record
        <$> optionalFieldOrNull "patches" "The names of the patches applied" .= recordPatches
        <*> requiredField "files" "The files that differ" .= recordFiles
        <*> optionalFieldOrNull "editedFiles" "The files that its hooks changed" .= recordEditedFiles
        <*> optionalFieldOrNull "sourceSubdir" "The directory inside the source that the build builds" .= recordSourceSubdir

-- | A file that differs, and how, which its diff shows as far as it can.
data ChangedFile = ChangedFile
  { changedFilePath :: !Text,
    changedFileContents :: !ContentsChange,
    changedFileMode :: !ModeChange
  }
  deriving (Show, Eq, Generic)

instance Validity ChangedFile where
  validate file =
    mconcat
      [ genericValidate file,
        declare "A file whose contents are the same changed its mode" $
          case (changedFileContents file, changedFileMode file) of
            (ContentsChangeNone, ModeChangeSwitched _ _) -> True
            (ContentsChangeNone, _) -> False
            (ContentsChangeDiffed, _) -> True
            (ContentsChangeIncomparable, _) -> True
      ]

-- [check:ref ChangesRecordFormat]
instance HasCodec ChangedFile where
  codec =
    object "ChangedFile" $
      ChangedFile
        <$> requiredField "path" "Its path inside the source, or inside the output that installs it" .= changedFilePath
        <*> requiredField "contents" "How its contents changed" .= changedFileContents
        <*> optionalFieldWithOmittedDefault "mode" ModeChangeNone "How whether its owner may execute it changed" .= changedFileMode

-- | How the contents of a file changed.
data ContentsChange
  = -- | They are the same, so only its mode changed.
    ContentsChangeNone
  | -- | Its diff shows how, as a unified diff.
    ContentsChangeDiffed
  | -- | Its diff says only that they differ, as diff does of a binary file,
    -- which shows nothing of how.
    ContentsChangeIncomparable
  deriving (Show, Eq, Generic)

instance Validity ContentsChange

-- [check:ref ChangesRecordFormat]
instance HasCodec ContentsChange where
  codec =
    stringConstCodec
      ( (ContentsChangeNone, "none")
          :| [ (ContentsChangeDiffed, "diffed"),
               (ContentsChangeIncomparable, "incomparable")
             ]
      )

-- | How whether the owner of a file may execute it changed, which its diff
-- shows as git does.
data ModeChange
  = -- | It did not, or that is not recorded, as of a symbolic link, which has
    -- no such mode, or of an installed script, whose state before it was
    -- edited is not kept.
    ModeChangeNone
  | -- | From the one to the other, which differ.
    ModeChangeSwitched !Executable !Executable
  | -- | The build created the file with this mode.
    ModeChangeCreated !Executable
  | -- | The build removed the file, which had this mode.
    ModeChangeRemoved !Executable
  deriving (Show, Eq, Generic)

instance Validity ModeChange where
  validate = validateModeChange

-- Every value of its modes is valid, so no test can make genericValidate
-- fail here, and its mutants are equivalent.
{-# ANN validateModeChange ("DisableMutations" :: String) #-}
validateModeChange :: ModeChange -> Validation
validateModeChange change =
  mconcat
    [ genericValidate change,
      validateSwitchDiffers change
    ]

validateSwitchDiffers :: ModeChange -> Validation
validateSwitchDiffers change =
  declare "A mode that switched differs from what it was" $ case change of
    ModeChangeSwitched before after -> before /= after
    ModeChangeNone -> True
    ModeChangeCreated _ -> True
    ModeChangeRemoved _ -> True

-- | The mode before and after, where the file was there.
instance HasCodec ModeChange where
  codec =
    dimapCodec
      ( \case
          (Nothing, Nothing) -> ModeChangeNone
          (Just before, Just after) -> ModeChangeSwitched before after
          (Nothing, Just after) -> ModeChangeCreated after
          (Just before, Nothing) -> ModeChangeRemoved before
      )
      ( \case
          ModeChangeNone -> (Nothing, Nothing)
          ModeChangeSwitched before after -> (Just before, Just after)
          ModeChangeCreated after -> (Nothing, Just after)
          ModeChangeRemoved before -> (Just before, Nothing)
      )
      $ object "ModeChange"
      $ (,)
        <$> optionalFieldOrNull "before" "Its mode before, where it was there" .= fst
        <*> optionalFieldOrNull "after" "Its mode after, where it is there" .= snd

-- | Whether a file's owner may execute it.
data Executable
  = ExecutableAllowed
  | ExecutableForbidden
  deriving (Show, Eq, Generic)

instance Validity Executable

-- | As git writes the mode of a file.
instance HasCodec Executable where
  codec = stringConstCodec ((ExecutableForbidden, "100644") :| [(ExecutableAllowed, "100755")])

-- | Writes a record into a directory, with the diff of each of its files.
writeRecord :: Path Abs Dir -> Record -> [SB.ByteString] -> IO ()
writeRecord dir record diffs = do
  -- [check:ref ChangesRecordFormat]
  let diffsDir = dir </> [reldir|diffs|]
  ensureDir diffsDir
  LB.writeFile (fromAbsFile (dir </> [relfile|changes.json|])) (encodeJSONViaCodec record)
  forM_ (zip [0 :: Int ..] diffs) $ \(index, diff) -> do
    file <- (diffsDir </>) <$> parseRelFile (show @Int index)
    SB.writeFile (fromAbsFile file) diff

-- | Reads a record from a directory, with the diff of each of its files.
readRecord :: Path Abs Dir -> IO (Record, [SB.ByteString])
readRecord dir = do
  -- [check:ref ChangesRecordFormat]
  decoded <- eitherDecodeJSONViaCodec <$> LB.readFile (fromAbsFile (dir </> [relfile|changes.json|]))
  case decoded of
    Left err -> ioError (userError (unwords ["Could not read the record of changes in", fromAbsDir dir, err]))
    Right record -> do
      diffs <- forM (zipWith const [0 :: Int ..] (recordFiles record)) $ \index -> do
        file <- ((dir </> [reldir|diffs|]) </>) <$> parseRelFile (show @Int index)
        SB.readFile (fromAbsFile file)
      pure (record, diffs)

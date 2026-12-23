{-# LANGUAGE LambdaCase #-}

-- | Reads its instructions from the command line, and unpacks a source or
-- scans a store path as they say.
module Licensure.Store.Run
  ( runLicensureStore,
  )
where

import Autodocodec (encodeJSONViaCodec)
import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as LB
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import Licensure.Store.OptParse
import Licensure.Store.Scan
import Licensure.Store.Unpack
import Path
import Path.IO (ensureDir)

-- | A build has no locale, so the names of the files it unpacks and scans,
-- which can hold what is not ASCII, are UTF-8 whatever the locale says.
-- It reads the command line, so the test suite cannot run it; the checks of
-- nix/e2e run it.
{-# ANN runLicensureStore ("DisableMutations" :: String) #-}
runLicensureStore :: IO ()
runLicensureStore = do
  -- //ROUNDTRIP keeps file names and arguments that are not UTF-8 intact
  -- rather than failing on them.
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setForeignEncoding
  setLocaleEncoding utf8
  getInstructions >>= \case
    InstructionsUnpack settings -> runUnpack settings
    InstructionsExtract settings -> runExtract settings
    InstructionsScan settings -> runScan settings

-- | Unpacks a source, or the files at its top alone.
-- It hands what it reads on to unpackSource, which runs unzip, which the test
-- suite does not have, so the checks of nix/e2e cover it.
{-# ANN runUnpack ("DisableMutations" :: String) #-}
runUnpack :: UnpackSettings -> IO ()
runUnpack settings =
  unpackSource (unpackSettingsOutDir settings) (unpackSettingsExtent settings) (unpackSettingsSource settings)

-- | Unpacks the files of a source that fulfilments name, beside links to what
-- was unpacked of it.
-- It hands what it reads on to extractNamedFiles, which runs unzip, which the
-- test suite does not have, so the checks of nix/e2e cover it.
{-# ANN runExtract ("DisableMutations" :: String) #-}
runExtract :: ExtractSettings -> IO ()
runExtract settings = do
  forM_ (extractSettingsUnpackedDir settings) $ \unpackedDir -> linkSources unpackedDir (extractSettingsOutDir settings)
  extractNamedFiles (extractSettingsOutDir settings) (extractSettingsSource settings) (extractSettingsFiles settings)

-- | Writes what the first stage needs of what a store path holds.
-- It reads the command line, so only the checks of nix/e2e run it; what it
-- writes is scanStorePath.
{-# ANN runScan ("DisableMutations" :: String) #-}
runScan :: ScanSettings -> IO ()
runScan settings = do
  let outDir = scanSettingsOutDir settings
  ensureDir outDir
  scanStaticArchive (scanSettingsStorePath settings) >>= LB.writeFile (fromAbsFile (outDir </> staticArchiveScanFile)) . encodeJSONViaCodec
  scanStorePath (scanSettingsStorePath settings) >>= LB.writeFile (fromAbsFile (outDir </> storePathScanFile)) . encodeJSONViaCodec

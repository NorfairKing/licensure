{-# LANGUAGE CPP #-}

-- | The units that the components of a configured Cabal package depend on,
-- one per line and each once, sorted, but for its test suites and
-- benchmarks, which are never shipped, and but for its own components,
-- because what those depend on is among these already.
-- It is compiled against the Cabal that the package's Setup.hs was built
-- with, because that Cabal wrote the build configuration it reads.
module Main (main) where

import qualified Data.ByteString as SB
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Distribution.Simple.Configure (getPersistBuildConfig)
import Distribution.Simple.LocalBuildInfo (LocalBuildInfo, allComponentsInBuildOrder)
import Distribution.Types.ComponentLocalBuildInfo (ComponentLocalBuildInfo, componentLocalName, componentPackageDeps, componentUnitId)
import Distribution.Types.ComponentName (ComponentName (..))
import Distribution.Types.UnitId (unUnitId)
#if MIN_VERSION_Cabal(3,14,0)
import Distribution.Utils.Path (makeSymbolicPath)
#endif

main :: IO ()
main = do
  lbi <- readBuildConfig
  let shipped :: ComponentLocalBuildInfo -> Bool
      shipped clbi = case componentLocalName clbi of
        CTestName _ -> False
        CBenchName _ -> False
        _ -> True
  let components = allComponentsInBuildOrder lbi
  let own = Set.fromList (map (unUnitId . componentUnitId) components)
  let units = Set.difference (Set.fromList (map (unUnitId . fst) (concatMap componentPackageDeps (filter shipped components)))) own
  SB.putStr (TE.encodeUtf8 (Text.pack (unlines (Set.toAscList units))))

readBuildConfig :: IO LocalBuildInfo
#if MIN_VERSION_Cabal(3,14,0)
readBuildConfig = getPersistBuildConfig Nothing (makeSymbolicPath "dist")
#else
readBuildConfig = getPersistBuildConfig "dist"
#endif

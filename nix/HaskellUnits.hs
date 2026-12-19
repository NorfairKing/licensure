{-# LANGUAGE CPP #-}

-- | The units that the components of a configured Cabal package depend on,
-- one per line and each once, sorted, but for its test suites and
-- benchmarks, which are never shipped.
-- It is compiled against the Cabal that the package's Setup.hs was built
-- with, because that Cabal wrote the build configuration it reads.
module Main (main) where

import Data.List (nub, sort)
import Distribution.Simple.Configure (getPersistBuildConfig)
import Distribution.Simple.LocalBuildInfo (LocalBuildInfo, allComponentsInBuildOrder)
import Distribution.Types.ComponentLocalBuildInfo (ComponentLocalBuildInfo, componentLocalName, componentPackageDeps)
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
  mapM_ putStrLn (sort (nub (map (unUnitId . fst) (concatMap componentPackageDeps (filter shipped (allComponentsInBuildOrder lbi))))))

readBuildConfig :: IO LocalBuildInfo
#if MIN_VERSION_Cabal(3,14,0)
readBuildConfig = getPersistBuildConfig Nothing (makeSymbolicPath "dist")
#else
readBuildConfig = getPersistBuildConfig "dist"
#endif

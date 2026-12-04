-- | The one place licensure knows about a language: which files of a Haskell
-- library's source are compiled into what links against it, besides Haskell.
module Licensure.Cabal
  ( CabalForeign (..),
    cabalForeign,
  )
where

import qualified Data.ByteString as SB
import Data.Containers.ListUtils (nubOrd)
import Distribution.PackageDescription
  ( BuildInfo (asmSources, cSources, cmmSources, cxxSources, includeDirs, includes, installIncludes),
    Library (libBuildInfo),
    PackageDescription (library, subLibraries),
  )
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)

-- | What a library's foreign code is made of, by path inside its source.
data CabalForeign = CabalForeign
  { -- | The C, C++, assembly and Cmm sources it compiles.
    cabalForeignSources :: ![FilePath],
    -- | Where the headers they may include are.
    cabalForeignIncludeDirs :: ![FilePath],
    -- | The headers it names, relative to its include directories.
    cabalForeignHeaders :: ![FilePath]
  }
  deriving (Show, Eq)

-- | The foreign code of its libraries, whatever its flags, from the contents
-- of its cabal file.
-- What only its executables, tests and benchmarks compile is left out,
-- because nothing that links against the library gets it.
cabalForeign :: SB.ByteString -> Maybe CabalForeign
cabalForeign contents = do
  description <- flattenPackageDescription <$> parseGenericPackageDescriptionMaybe contents
  let buildInfos = map libBuildInfo (maybe [] pure (library description) ++ subLibraries description)
  let collect :: (BuildInfo -> [FilePath]) -> [FilePath]
      collect field = nubOrd (concatMap field buildInfos)
  pure
    CabalForeign
      { cabalForeignSources =
          collect
            ( \buildInfo ->
                concat
                  [ cSources buildInfo,
                    cxxSources buildInfo,
                    asmSources buildInfo,
                    cmmSources buildInfo
                  ]
            ),
        cabalForeignIncludeDirs = collect includeDirs,
        cabalForeignHeaders = collect (\buildInfo -> includes buildInfo ++ installIncludes buildInfo)
      }

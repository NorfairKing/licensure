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
import Path

-- | What a library's foreign code is made of, inside its source.
data CabalForeign = CabalForeign
  { -- | The C, C++, assembly and Cmm sources it compiles.
    cabalForeignSources :: ![Path Rel File],
    -- | Where the headers they may include are.
    cabalForeignIncludeDirs :: ![Path Rel Dir],
    -- | The headers it names, relative to its include directories.
    cabalForeignHeaders :: ![Path Rel File]
  }
  deriving (Show, Eq)

-- | The foreign code of its libraries, whatever its flags, from the contents
-- of its cabal file.
-- What only its executables, tests and benchmarks compile is left out,
-- because nothing that links against the library gets it.
-- None where a path it names is not inside its source, because what that
-- compiles cannot be looked at.
cabalForeign :: SB.ByteString -> Maybe CabalForeign
cabalForeign contents = do
  description <- flattenPackageDescription <$> parseGenericPackageDescriptionMaybe contents
  let buildInfos = map libBuildInfo (maybe [] pure (library description) ++ subLibraries description)
  let collect :: (BuildInfo -> [String]) -> [String]
      collect field = nubOrd (concatMap field buildInfos)
  sources <- traverse parseRelFile (collect (\buildInfo -> concat [cSources buildInfo, cxxSources buildInfo, asmSources buildInfo, cmmSources buildInfo]))
  dirs <- traverse parseRelDir (collect includeDirs)
  headers <- traverse parseRelFile (collect (\buildInfo -> includes buildInfo ++ installIncludes buildInfo))
  pure
    CabalForeign
      { cabalForeignSources = sources,
        cabalForeignIncludeDirs = dirs,
        cabalForeignHeaders = headers
      }

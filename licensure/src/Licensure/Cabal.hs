-- | The one place licensure knows about a language: which files of a Haskell
-- library's source are compiled into what links against it, besides Haskell.
module Licensure.Cabal
  ( compiledForeignSources,
  )
where

import qualified Data.ByteString as SB
import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import qualified Data.Text as Text
import Distribution.PackageDescription
  ( BuildInfo (asmSources, cSources, cmmSources, cxxSources),
    Library (libBuildInfo),
    PackageDescription (library, subLibraries),
  )
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)

-- | The C, C++, assembly and Cmm sources its libraries compile, whatever its
-- flags, from the contents of its cabal file.
-- What only its executables, tests and benchmarks compile is left out,
-- because nothing that links against the library gets it.
compiledForeignSources :: SB.ByteString -> Maybe [Text]
compiledForeignSources contents = do
  description <- flattenPackageDescription <$> parseGenericPackageDescriptionMaybe contents
  let libraries = maybe [] pure (library description) ++ subLibraries description
  let buildInfoSources :: BuildInfo -> [Text]
      buildInfoSources buildInfo =
        map Text.pack (concat [cSources buildInfo, cxxSources buildInfo, asmSources buildInfo, cmmSources buildInfo])
  pure (nubOrd (concatMap (buildInfoSources . libBuildInfo) libraries))

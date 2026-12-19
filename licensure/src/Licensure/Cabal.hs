{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Which files of a Haskell package's source, besides Haskell, are compiled
-- into what links against it or into its programs.
module Licensure.Cabal
  ( CabalForeign (..),
    Components (..),
    cabalForeign,
    quotedIncludes,
    resolveInclude,
  )
where

import Control.Monad (foldM)
import qualified Data.ByteString as SB
import Data.Containers.ListUtils (nubOrd)
import qualified Data.List as List
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Distribution.PackageDescription
  ( BuildInfo (asmSources, cSources, cmmSources, cxxSources, includeDirs, includes, installIncludes),
    Executable (buildInfo),
    ForeignLib (foreignLibBuildInfo),
    Library (libBuildInfo),
    PackageDescription (executables, foreignLibs, library, subLibraries),
  )
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
#if MIN_VERSION_Cabal_syntax(3,14,0)
import Distribution.Utils.Path (getSymbolicPath)
#endif
import Path

-- | What a package's foreign code is made of, inside its source.
data CabalForeign = CabalForeign
  { -- | The C, C++, assembly and Cmm sources it compiles.
    cabalForeignSources :: ![Path Rel File],
    -- | Where the headers they may include are.
    cabalForeignIncludeDirs :: ![Path Rel Dir],
    -- | The headers it names, relative to its include directories.
    cabalForeignHeaders :: ![Path Rel File]
  }
  deriving (Show, Eq)

-- | Which components of a package can end up in what is distributed.
data Components
  = -- | Its libraries, which are compiled into what links against them.
    ComponentsLibraries
  | -- | Its libraries, its executables and its foreign libraries, for a
    -- package whose programs are shipped.
    -- A foreign library is shipped as a shared library of its own, as a
    -- program is, rather than compiled into what links against the package.
    ComponentsLibrariesAndExecutables

-- | The foreign code of the given components of a package, whatever its
-- flags, from the contents of its cabal file.
-- What only its tests and benchmarks compile is always left out, because they
-- are never shipped.
-- None where the cabal file does not parse, or where a path it names is not
-- inside its source, because what that compiles cannot be looked at.
cabalForeign :: Components -> SB.ByteString -> Maybe CabalForeign
cabalForeign components contents = do
  description <- flattenPackageDescription <$> parseGenericPackageDescriptionMaybe contents
  let libraries = map libBuildInfo (maybe [] pure (library description) ++ subLibraries description)
  let buildInfos = case components of
        ComponentsLibraries -> libraries
        ComponentsLibrariesAndExecutables -> libraries ++ map buildInfo (executables description) ++ map foreignLibBuildInfo (foreignLibs description)
  let collect :: (BuildInfo -> [String]) -> [String]
      collect field = nubOrd (concatMap field buildInfos)
  sources <- traverse parseRelFile (collect (\info -> map getSymbolicPath (concat [cSources info, cxxSources info, asmSources info, cmmSources info])))
  dirs <- traverse parseRelDir (collect (map getSymbolicPath . includeDirs))
  headers <- traverse parseRelFile (collect (\info -> map getSymbolicPath (includes info) ++ map getSymbolicPath (installIncludes info)))
  pure
    CabalForeign
      { cabalForeignSources = sources,
        cabalForeignIncludeDirs = dirs,
        cabalForeignHeaders = headers
      }

-- | The paths a C source includes in quotes, which a C compiler looks for
-- beside the source first.
quotedIncludes :: SB.ByteString -> [String]
quotedIncludes contents =
  [ Text.unpack path
  | line <- Text.lines (TE.decodeUtf8Lenient contents),
    Just afterHash <- [Text.stripPrefix "#" (Text.stripStart line)],
    Just afterInclude <- [Text.stripPrefix "include" (Text.stripStart afterHash)],
    Just quoted <- [Text.stripPrefix "\"" (Text.stripStart afterInclude)],
    (path, closing) <- [Text.breakOn "\"" quoted],
    not (Text.null path),
    not (Text.null closing)
  ]

-- | Where a path that a source in the given directory includes is, relative
-- to the root of the source, if it is inside it.
resolveInclude :: Path Rel Dir -> String -> Maybe (Path Rel File)
resolveInclude dir included =
  let step :: [String] -> String -> Maybe [String]
      step reversed = \case
        "." -> Just reversed
        "" -> Just reversed
        ".." -> case reversed of
          [] -> Nothing
          _ : rest -> Just rest
        component -> Just (component : reversed)
      components = splitOn '/' (toFilePath dir) ++ splitOn '/' included
   in case included of
        '/' : _ -> Nothing
        _ ->
          foldM step [] components >>= \case
            [] -> Nothing
            reversed -> parseRelFile (List.intercalate "/" (reverse reversed))

#if !MIN_VERSION_Cabal_syntax(3,14,0)
-- | Before Cabal-syntax 3.14, the paths of a cabal file were plain strings.
getSymbolicPath :: path -> path
getSymbolicPath = id
#endif

splitOn :: Char -> String -> [String]
splitOn separator string = case break (== separator) string of
  (component, []) -> [component]
  (component, _ : rest) -> component : splitOn separator rest

{-# LANGUAGE OverloadedStrings #-}

-- | Where a build's source root is, by the value stdenv's sourceRoot has once
-- unpacking is done.
-- That value is a path relative to where unpacking ran, whose first
-- component is the directory unpacking created, unless unpacking left the
-- source in that directory itself.
-- A hook after unpacking can change it, such as cabal2nix's --subpath,
-- which appends a directory inside the source.
module Licensure.Records.SourceRoot
  ( RootChange (..),
    rootChange,
    sourceSubdir,
    insideDirectory,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

-- | How the source root of a build relates to the one unpacking alone left.
data RootChange
  = -- | It is that one.
    RootChangeSame
  | -- | It is the directory at this path inside that one.
    RootChangeInside !Text
  | -- | It is one that unpacking alone did not leave, such as where a hook
    -- renamed it, so the two can only be compared as they are.
    RootChangeElsewhere
  deriving (Show, Eq)

-- | How the source root of a build relates to the one unpacking alone left,
-- given the sourceRoot of unpacking alone and that of the build.
rootChange :: Text -> Text -> RootChange
rootChange unpacked built =
  case (componentsOf unpacked, componentsOf built) of
    _ | unpacked == built -> RootChangeSame
    (Just unpackedComponents, Just builtComponents)
      | unpackedComponents == builtComponents -> RootChangeSame
      | unpackedComponents == take (length unpackedComponents) builtComponents ->
          RootChangeInside (Text.intercalate "/" (drop (length unpackedComponents) builtComponents))
    _ -> RootChangeElsewhere

-- | The directory inside its source that a build builds, where that is not
-- the root of the source, given the sourceRoot of unpacking alone and that of
-- the build.
-- Nothing where the build's sourceRoot is not a relative path.
sourceSubdir :: Text -> Text -> Maybe Text
sourceSubdir unpacked built = do
  builtComponents <- componentsOf built
  -- Unpacking leaves the source in a directory of its own unless it leaves it
  -- where it ran.
  let inner = if componentsOf unpacked == Just [] then builtComponents else drop 1 builtComponents
  if null inner then Nothing else Just (Text.intercalate "/" inner)

-- | What is said of the files inside a directory of a source root, by their
-- paths inside that directory.
insideDirectory :: Text -> Map Text a -> Map Text a
insideDirectory dir byPath =
  Map.fromList [(inner, value) | (path, value) <- Map.toList byPath, Just inner <- [Text.stripPrefix (Text.concat [dir, "/"]) path]]

-- | The components of a relative path, or Nothing for an absolute one.
componentsOf :: Text -> Maybe [Text]
componentsOf path
  | "/" `Text.isPrefixOf` path = Nothing
  | otherwise = Just (filter (`notElem` ["", "."]) (Text.splitOn "/" path))

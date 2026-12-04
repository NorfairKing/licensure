{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The second stage: for every obligation the first stage found, what
-- fulfils it, and so what a licenses page lists.
-- It fails on every obligation nothing fulfils, reporting every problem at
-- once.
--
-- Only the files at the root of a source count as its license files: one
-- further down is one the source vendors along with something else, whose
-- notice a fulfilment of the vendored code points at.
-- A source with several different ones at its root needs a fulfilment to
-- choose which apply, because no rule here could tell.
module Licensure.Fulfil
  ( FulfilInputs (..),
    Source (..),
    fulfil,
    fulfilmentFor,
    FulfilProblem (..),
    renderFulfilProblem,
    noticeComment,
    licenseText,
    isLicenseFile,
  )
where

import qualified Data.ByteString as SB
import Data.Char (isDigit, isSpace, toUpper)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (lefts, partitionEithers)
import Data.List (isPrefixOf, isSuffixOf, sortOn)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TE
import Licensure
import Licensure.Fulfilments
import Licensure.Manifest (Origin (..), StorePath (..))
import Licensure.Obligations
import Path

-- | What the second stage reads from the disk.
data FulfilInputs = FulfilInputs
  { -- | By the store path of each source.
    fulfilInputsSources :: !(Map StorePath Source),
    -- | The standard license texts that vendored code asks for and exist.
    fulfilInputsSpdxTexts :: !(Map License Text),
    -- | The notices given outright, by their store path.
    fulfilInputsTexts :: !(Map StorePath Text)
  }
  deriving (Show, Eq)

data Source = Source
  { sourceRootFiles :: ![(Text, SB.ByteString)],
    -- | The files that vendored code's fulfilments name and exist, by their
    -- path inside the source.
    sourceNamedFiles :: !(Map (Path Rel File) Text)
  }
  deriving (Show, Eq)

emptySource :: Source
emptySource =
  Source
    { sourceRootFiles = [],
      sourceNamedFiles = Map.empty
    }

fulfil :: Obligations -> Fulfilments -> FulfilInputs -> Either [FulfilProblem] Licenses
fulfil obligations fulfilments inputs =
  let owing = filter owesAnything (unObligations obligations)
      results = [(owedPartUse part, fulfilPart inputs (fulfilmentFor fulfilments (owedPartName part)) part) | part <- owing]
      problems = concat [partProblems | (_, Left partProblems) <- results] ++ staleFulfilmentProblems obligations fulfilments
      inSection :: Section -> [Part]
      inSection section = sortOn (\part -> (partName part, partVersion part)) [part | (use, Right part) <- results, use == section]
   in case problems of
        [] ->
          Right
            Licenses
              { licensesStatic = inSection SectionStatic,
                licensesDynamic = inSection SectionDynamic,
                licensesShipped = inSection SectionShipped,
                licensesEmbedded = inSection SectionEmbedded
              }
        _ -> Left problems

-- | The user's fulfilment of a part, or else how licensure knows it is
-- fulfilled.
-- The user's replaces licensure's whole, so that what they wrote is all
-- there is to read about the part.
fulfilmentFor :: Fulfilments -> Text -> (Fulfilment, Origin)
fulfilmentFor fulfilments name =
  case Map.lookup name (fulfilmentsParts fulfilments) of
    Just fulfilment -> (fulfilment, OriginUser)
    Nothing -> (Map.findWithDefault emptyFulfilment name (fulfilmentsKnown fulfilments), OriginKnown)

fulfilPart :: FulfilInputs -> (Fulfilment, Origin) -> OwedPart -> Either [FulfilProblem] Part
fulfilPart inputs (fulfilment, origin) part =
  let name = owedPartName part
      source = maybe emptySource (\path -> Map.findWithDefault emptySource path (fulfilInputsSources inputs)) (owedPartSource part)
      textResult = case foundText of
        Right Nothing | owedNotice (owedPartOwed part) -> Left (FulfilProblemNoNotice name)
        _ -> foundText
      -- Where finding it already failed, that is the problem to report, and
      -- not that the vendored code's notice is not in it.
      hasText = case textResult of
        Left _ -> True
        Right text -> isJust text
      foundText = case fulfilmentText fulfilment of
        Just file -> maybe (Left (FulfilProblemTextMissing name file)) (Right . Just) (Map.lookup file (fulfilInputsTexts inputs))
        Nothing ->
          let chosen = licenseText name (fulfilmentLicenseFiles fulfilment) (sourceRootFiles source)
           in case origin of
                OriginUser -> chosen
                -- What licensure knows may be about another version of the
                -- part, which needed a choice where this one needs none.
                OriginKnown -> case chosen of
                  Left (FulfilProblemChoiceUnneeded _) -> licenseText name Nothing (sourceRootFiles source)
                  _ -> chosen
      sourcesResult
        | owedSource (owedPartOwed part) = case fromMaybe (owedPartSources part) (fulfilmentSources fulfilment) of
            [] -> Left (FulfilProblemNoSource (owedPartUse part) name)
            sources -> Right (map unStorePath sources)
        | otherwise = Right []
      (vendoredProblems, vendored) =
        partitionEithers
          [ vendoredPart inputs name source hasText (Map.findWithDefault emptyVendoredFulfilment (owedVendoredName code) (fulfilmentVendored fulfilment)) code
          | code <- owedPartVendored part
          ]
   in case (textResult, sourcesResult, concat vendoredProblems) of
        (Right text, Right sources, []) ->
          Right
            Part
              { partName = name,
                partVersion = owedPartVersion part,
                partLicenses = owedPartLicenses part,
                partText = text,
                partVendored = vendored,
                partSources = sources
              }
        (text, sources, others) -> Left (concat [lefts [text], lefts [sources], others])

-- | The notice of code a part vendors, which the part's must hold where no
-- file of its own is given.
vendoredPart :: FulfilInputs -> Text -> Source -> Bool -> VendoredFulfilment -> OwedVendored -> Either [FulfilProblem] VendoredPart
vendoredPart inputs name source partHasText vendoredFulfilment code =
  let part = owedVendoredName code
      fileContents :: Path Rel File -> Either FulfilProblem Text
      fileContents file = maybe (Left (FulfilProblemVendoredFileMissing name part file)) Right (Map.lookup file (sourceNamedFiles source))
      licenseTexts = map fileContents (vendoredFulfilmentLicenseFiles vendoredFulfilment)
      noticeTexts =
        [ fileContents file >>= maybe (Left (FulfilProblemNoNoticeComment name part file)) Right . noticeComment
        | file <- vendoredFulfilmentNoticeFiles vendoredFulfilment
        ]
      spdxTexts =
        [ maybe (Left (FulfilProblemUnknownSpdxText name part license)) Right (Map.lookup license (fulfilInputsSpdxTexts inputs))
        | license <- vendoredFulfilmentSpdxTexts vendoredFulfilment
        ]
      inPart = vendoredFulfilmentInPartLicenseFiles vendoredFulfilment
   in case partitionEithers (concat [licenseTexts, noticeTexts, spdxTexts]) of
        ([], texts)
          | inPart && not partHasText -> Left [FulfilProblemNoPartTextForVendored name part]
          | null texts && not inPart && owedVendoredNotice code -> Left [FulfilProblemNoVendoredNotice name part]
          | otherwise ->
              Right
                VendoredPart
                  { vendoredPartName = part,
                    vendoredPartLicenses = owedVendoredLicenses code,
                    vendoredPartText = case texts of
                      [] -> Nothing
                      _ -> Just (Text.intercalate "\n" texts)
                  }
        (problems, _) -> Left problems

-- | The first comment of a C source that is about its copyright: a block
-- comment, or else a run of line comments.
-- Not simply the first comment, because some sources start with another one
-- and put their notice further down.
noticeComment :: Text -> Maybe Text
noticeComment contents =
  let isAboutCopyright :: Text -> Bool
      isAboutCopyright comment =
        let lower = Text.toLower comment
         in any (`Text.isInfixOf` lower) ["copyright", "public domain"]
      blockComments :: Text -> [Text]
      blockComments rest =
        let (_, start) = Text.breakOn "/*" rest
            (body, end) = Text.breakOn "*/" start
         in if Text.null end
              then []
              else Text.concat [body, "*/"] : blockComments (Text.drop 2 end)
      isLineComment :: Text -> Bool
      isLineComment = ("//" `Text.isPrefixOf`)
      lineCommentRuns :: [Text] -> [Text]
      lineCommentRuns sourceLines =
        [ Text.unlines (NE.toList run)
        | run <- NE.groupWith isLineComment sourceLines,
          isLineComment (NE.head run)
        ]
   in case filter isAboutCopyright (blockComments contents ++ lineCommentRuns (map Text.stripStart (Text.lines contents))) of
        comment : _ -> Just comment
        [] -> Nothing

-- | The notice in the license files at the root of a source, given which of
-- them a fulfilment chose, if it chose.
-- Several files are shown one after the other, a blank line apart.
-- Files that differ only in their whitespace and digits, such as one license
-- twice with different copyright years, count as one.
licenseText :: Text -> Maybe [Text] -> [(Text, SB.ByteString)] -> Either FulfilProblem (Maybe Text)
licenseText name choice rootFiles =
  let candidates = [file | (file, _) <- rootFiles, isLicenseFile file]
      contentsOf :: Text -> Maybe SB.ByteString
      contentsOf file = lookup file rootFiles
      distinct = nubOrdOn (fmap essence . contentsOf) candidates
      textOf :: [SB.ByteString] -> Maybe Text
      textOf = \case
        [] -> Nothing
        contents -> Just (TE.decodeUtf8Lenient (SB.intercalate "\n" contents))
   in case choice of
        Nothing -> case distinct of
          [] -> Right Nothing
          [file] -> Right (textOf (maybe [] pure (contentsOf file)))
          _ -> Left (FulfilProblemAmbiguous name candidates)
        Just chosen
          | length distinct <= 1 -> Left (FulfilProblemChoiceUnneeded name)
          | otherwise ->
              textOf
                <$> traverse
                  (\file -> maybe (Left (FulfilProblemChoiceMissing name file candidates)) Right (contentsOf file))
                  chosen

-- | What is left of a license file without its whitespace and digits.
essence :: SB.ByteString -> Text
essence = Text.filter (\c -> not (isSpace c || isDigit c)) . TE.decodeUtf8Lenient

isLicenseFile :: Text -> Bool
isLicenseFile file =
  let upper = map toUpper (Text.unpack file)
   in any (`isPrefixOf` upper) ["LICENSE", "LICENCE", "COPYING", "COPYRIGHT", "NOTICE"]
        && not (any (`isSuffixOf` upper) [".C", ".H", ".PL", ".PM", ".SH", ".IN", ".AM"])

owesAnything :: OwedPart -> Bool
owesAnything part =
  let owed = owedPartOwed part
   in owedNotice owed || owedSource owed || any owedVendoredNotice (owedPartVendored part)

-- | The fulfilments that match nothing owed any more.
staleFulfilmentProblems :: Obligations -> Fulfilments -> [FulfilProblem]
staleFulfilmentProblems obligations fulfilments =
  let parts = Map.fromList [(owedPartName part, part) | part <- unObligations obligations, owesAnything part]
   in concat
        [ case Map.lookup name parts of
            Nothing -> [FulfilProblemStale name]
            Just part ->
              let vendoredNames = Set.fromList (map owedVendoredName (owedPartVendored part))
               in [FulfilProblemStaleVendored name vendored | vendored <- Map.keys (fulfilmentVendored fulfilment), not (Set.member vendored vendoredNames)]
        | (name, fulfilment) <- Map.toList (fulfilmentsParts fulfilments)
        ]

data FulfilProblem
  = FulfilProblemTextMissing !Text !StorePath
  | FulfilProblemNoSource !Section !Text
  | FulfilProblemVendoredFileMissing !Text !Text !(Path Rel File)
  | FulfilProblemNoNoticeComment !Text !Text !(Path Rel File)
  | FulfilProblemUnknownSpdxText !Text !Text !License
  | FulfilProblemAmbiguous !Text ![Text]
  | FulfilProblemChoiceUnneeded !Text
  | FulfilProblemChoiceMissing !Text !Text ![Text]
  | FulfilProblemStale !Text
  | FulfilProblemStaleVendored !Text !Text
  | FulfilProblemNoNotice !Text
  | FulfilProblemNoVendoredNotice !Text !Text
  | FulfilProblemNoPartTextForVendored !Text !Text
  deriving (Show, Eq)

renderFulfilProblem :: FulfilProblem -> String
renderFulfilProblem = \case
  FulfilProblemTextMissing name file ->
    unwords [concat [Text.unpack name, ":"], "its notice is given as", Text.unpack (unStorePath file), "which could not be read."]
  FulfilProblemNoSource use name ->
    unwords [concat [Text.unpack name, ":"], "it is a", Text.unpack (renderSection use), "part whose source must come along, but nixpkgs names none, so give its sources in its fulfilment."]
  FulfilProblemVendoredFileMissing name part file ->
    unwords [concat [Text.unpack name, ":"], "the notice of", Text.unpack part, "is said to be in", fromRelFile file, "which its source does not hold."]
  FulfilProblemNoNoticeComment name part file ->
    unwords [concat [Text.unpack name, ":"], "the notice of", Text.unpack part, "is said to be in a comment of", fromRelFile file, "about its copyright, which has none."]
  FulfilProblemUnknownSpdxText name part license ->
    unwords [concat [Text.unpack name, ":"], "the notice of", Text.unpack part, "takes the standard text of", Text.unpack (renderLicense license), "which has none."]
  FulfilProblemAmbiguous name candidates ->
    unwords [concat [Text.unpack name, ":"], "its source holds several different license files, so choose which make its notice in its fulfilment's licenseFiles:", unwords (map Text.unpack candidates)]
  FulfilProblemChoiceUnneeded name ->
    unwords [concat [Text.unpack name, ":"], "license files are chosen, but its source holds at most one, so the choice can go."]
  FulfilProblemChoiceMissing name file candidates ->
    unwords [concat [Text.unpack name, ":"], "the chosen license file", Text.unpack file, "is not at the root of its source, which holds:", unwords (map Text.unpack candidates)]
  FulfilProblemStale name ->
    unwords [concat [Text.unpack name, ":"], "it has a fulfilment, but owes nothing any more, so the fulfilment can go."]
  FulfilProblemStaleVendored name part ->
    unwords [concat [Text.unpack name, ":"], "its fulfilment says where the notice of", Text.unpack part, "is, but it vendors no such code any more, so that can go."]
  FulfilProblemNoNotice name ->
    unwords [concat [Text.unpack name, ":"], "its licenses ask for its notice to be shown, but the root of its source holds no license file, so give its notice as a text in its fulfilment, or override its obligations if none is owed."]
  FulfilProblemNoVendoredNotice name part ->
    unwords [concat [Text.unpack name, ":"], "the licenses of", Text.unpack part, "ask for its notice to be shown, so say in its fulfilment's vendored where that is, or that it is in the license files of the part with inPartLicenseFiles."]
  FulfilProblemNoPartTextForVendored name part ->
    unwords [concat [Text.unpack name, ":"], "the notice of", Text.unpack part, "is said to be among its license files, but it has none."]

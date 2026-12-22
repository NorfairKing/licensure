{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The notice of a part whose source holds none of its own, though it says
-- it is under a license whose text begins with a copyright to fill in and
-- holds nothing else of any one licensor, such as MIT: that text as SPDX
-- lists it, with the part's copyright in its place.
module Licensure.Notice
  ( noticeOfLicense,
    noticeOf,
    NoticeProblem (..),
    renderNoticeProblem,
  )
where

import Data.Char (isSpace)
import Data.List (dropWhileEnd, findIndices, intercalate)
import Data.Text (Text)
import qualified Data.Text as Text
import Licensure.LicenseName (LicenseName (..), renderLicenseName)

-- | The notice of a part under a license, by its SPDX identifier, made of
-- the text of the license as SPDX lists it, given the template SPDX matches
-- it with, with the copyright given in place of the copyright it holds,
-- where licensure makes notices of that license at all.
-- Only of licenses whose text is known to hold nothing of any one licensor
-- but its copyright, as a text that kept the name of another licensor, or
-- the copyright of the license document itself, or a placeholder for the
-- licensor to fill in, would misattribute the part.
noticeOfLicense :: Text -> Text -> Text -> Text -> Either NoticeProblem Text
noticeOfLicense license template text copyright
  | license `elem` noticeLicenses = noticeOf template text copyright
  | otherwise = Left NoticeProblemNotListed

-- | The SPDX identifiers of the licenses licensure makes notices of.
-- [check:tag NoticeLicenses] nix/licenses.nix lists these to its users, so
-- keep the two in step.
noticeLicenses :: [Text]
noticeLicenses = map renderLicenseName [LicenseName0BSD, LicenseNameBSD2Clause, LicenseNameBSD3Clause, LicenseNameMIT]

-- | The text of a license as SPDX lists it, with the copyright given in place
-- of the copyright it holds, given the template SPDX matches the license
-- with.
-- Only the template marks which of the text is its copyright, but it is no
-- text to show, so the copyright is found in the text as the paragraph just
-- before the first line that follows the copyright in the template.
-- A license whose template has text that is not optional before its
-- copyright, such as Apache-2.0, whose copyright is that of an example in its
-- appendix, is refused, as its notice is not that text with a copyright.
-- So is one whose text words what the template leaves to each licensor
-- otherwise than the template does, such as ISC's, which names ISC where its
-- template says the author, as its notice would name that licensor.
noticeOf :: Text -> Text -> Text -> Either NoticeProblem Text
noticeOf template text copyright =
  case Text.breakOn copyrightVariable template of
    (_, "") -> Left NoticeProblemNoCopyright
    (heading, variable)
      | not (Text.all isSpace (withoutOptionals heading)) -> Left NoticeProblemNotHeading
      | otherwise ->
          let afterCopyright = Text.drop 2 (snd (Text.breakOn ">>" variable))
              anchor = Text.concat (take 1 (filter (not . Text.null) (map normalised (Text.lines (fst (Text.breakOn "<<" afterCopyright))))))
              (before, from) = break ((anchor `Text.isPrefixOf`) . normalised) (Text.lines text)
              (title, paragraph) = lastParagraph (dropWhileEnd isBlank before)
           in if not (all (`Text.isInfixOf` normalised text) (originalsOf afterCopyright))
                then Left NoticeProblemNotGeneric
                else
                  if null from || null paragraph
                    then Left NoticeProblemNotFound
                    else Right (Text.unlines (concat [title, Text.lines copyright, [""], from]))

-- | Lines split before their last paragraph, which runs from the last blank
-- line to their end.
lastParagraph :: [Text] -> ([Text], [Text])
lastParagraph textLines = splitAt (foldl' (\_ index -> index + 1) 0 (findIndices isBlank textLines)) textLines

copyrightVariable :: Text
copyrightVariable = "<<var;name=\"copyright\";"

-- | A template without what it marks as optional.
withoutOptionals :: Text -> Text
withoutOptionals template =
  case Text.breakOn "<<beginOptional>>" template of
    (before, "") -> before
    (before, optional) -> Text.concat [before, withoutOptionals (Text.drop (Text.length "<<endOptional>>") (snd (Text.breakOn "<<endOptional>>" optional)))]

-- | The words a template has where it leaves the wording to each licensor,
-- but for what is optional, each with its words separated as by
-- 'normalised'.
originalsOf :: Text -> [Text]
originalsOf = originalsIn . withoutOptionals

originalsIn :: Text -> [Text]
originalsIn template =
  case Text.breakOn "original=\"" template of
    (_, "") -> []
    (_, variable) ->
      let (original, rest) = Text.breakOn "\"" (Text.drop (Text.length "original=\"") variable)
       in normalised original : originalsIn rest

-- | Text with its words separated by single spaces, as SPDX's templates and
-- texts space and break them differently.
normalised :: Text -> Text
normalised = Text.unwords . Text.words

isBlank :: Text -> Bool
isBlank = Text.all isSpace

data NoticeProblem
  = NoticeProblemNoCopyright
  | NoticeProblemNotHeading
  | NoticeProblemNotGeneric
  | NoticeProblemNotFound
  | NoticeProblemNotListed
  deriving (Show, Eq)

renderNoticeProblem :: NoticeProblem -> String
renderNoticeProblem = \case
  NoticeProblemNoCopyright -> "its SPDX template marks no copyright to fill in."
  NoticeProblemNotHeading -> "its SPDX template has text before its copyright, so that copyright is not the one its notice begins with."
  NoticeProblemNotGeneric -> "its SPDX text words what its template leaves to each licensor as one licensor of it does, so a notice made of it would be that licensor's."
  NoticeProblemNotFound -> "its SPDX text has no paragraph right before the line that follows the copyright in its template, so licensure cannot tell which of it is the copyright."
  NoticeProblemNotListed -> unwords ["licensure makes notices only of the SPDX texts of licenses it knows hold nothing of any one licensor but the copyright it replaces, which are:", concat [intercalate ", " (map Text.unpack noticeLicenses), "."]]

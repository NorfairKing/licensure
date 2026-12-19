{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Which licenses something is under, as an SPDX license expression: all of
-- those joined by AND apply, and the recipient chooses one of those joined
-- by OR.
module Licensure.LicenseExpression
  ( Expression (..),
    expressionCodec,
    alternatives,
    alternativesOfAll,
    expressionLeaves,
    mapLeaves,
    joinExpression,
    allOf,
    renderExpression,
    parseLicenseExpression,
    LicenseExpressionError (..),
  )
where

import Autodocodec
import Data.Char (isAlphaNum)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Validity
import GHC.Generics (Generic)
import Licensure.LicenseName

-- | An expression over leaves of some type, such as licenses.
-- A conjunction or disjunction joins at least two operands, so that no single
-- leaf is also a one-operand AND or OR.
data Expression a
  = ExpressionLeaf !a
  | ExpressionAnd !(Expression a) !(NonEmpty (Expression a))
  | ExpressionOr !(Expression a) !(NonEmpty (Expression a))
  deriving (Show, Eq, Generic)

instance (Validity a) => Validity (Expression a)

-- | A leaf as its own codec has it, and a conjunction or disjunction as an
-- object holding its operands under the key "and" or "or".
expressionCodec :: forall a. JSONCodec a -> JSONCodec (Expression a)
expressionCodec leafCodec =
  let fromEither :: Either (Expression a, NonEmpty (Expression a)) (Either (Expression a, NonEmpty (Expression a)) a) -> Expression a
      fromEither = \case
        Left (first, rest) -> ExpressionAnd first rest
        Right (Left (first, rest)) -> ExpressionOr first rest
        Right (Right leaf) -> ExpressionLeaf leaf
      toEither :: Expression a -> Either (Expression a, NonEmpty (Expression a)) (Either (Expression a, NonEmpty (Expression a)) a)
      toEither = \case
        ExpressionAnd first rest -> Left (first, rest)
        ExpressionOr first rest -> Right (Left (first, rest))
        ExpressionLeaf leaf -> Right (Right leaf)
   in named "Expression" $
        dimapCodec fromEither toEither $
          eitherCodec
            (object "And" (requiredFieldWith' "and" (operandsCodec (expressionCodec leafCodec))))
            ( eitherCodec
                (object "Or" (requiredFieldWith' "or" (operandsCodec (expressionCodec leafCodec))))
                leafCodec
            )

-- | At least two operands.
operandsCodec :: JSONCodec b -> JSONCodec (b, NonEmpty b)
operandsCodec operandCodec =
  bimapCodec
    ( \case
        first : second : rest -> Right (first, second :| rest)
        _ -> Left "An AND or an OR needs at least two operands."
    )
    (\(first, rest) -> first : NE.toList rest)
    (listCodec operandCodec)

-- | Every choice the expression leaves, each the leaves that then all apply,
-- in the order the expression lists them.
alternatives :: Expression a -> NonEmpty [a]
alternatives = \case
  ExpressionLeaf leaf -> [leaf] :| []
  ExpressionOr first rest -> (first :| NE.toList rest) >>= alternatives
  ExpressionAnd first rest -> foldl' combine (alternatives first) (map alternatives (NE.toList rest))

-- | Every choice that expressions which all apply leave together.
-- An empty list of expressions leaves a single choice: that of no leaves at
-- all.
alternativesOfAll :: [Expression a] -> NonEmpty [a]
alternativesOfAll = foldr (combine . alternatives) ([] :| [])

combine :: NonEmpty [a] -> NonEmpty [a] -> NonEmpty [a]
combine lefts rights = do
  left <- lefts
  right <- rights
  pure (left ++ right)

-- | One expression of expressions that all apply, if there are any.
allOf :: [Expression a] -> Maybe (Expression a)
allOf = \case
  [] -> Nothing
  [only] -> Just only
  first : second : rest -> Just (ExpressionAnd first (second :| rest))

-- | The same expression over other leaves.
mapLeaves :: (a -> b) -> Expression a -> Expression b
mapLeaves f = \case
  ExpressionLeaf leaf -> ExpressionLeaf (f leaf)
  ExpressionAnd first rest -> ExpressionAnd (mapLeaves f first) (NE.map (mapLeaves f) rest)
  ExpressionOr first rest -> ExpressionOr (mapLeaves f first) (NE.map (mapLeaves f) rest)

-- | The expression with each leaf replaced by the expression it holds.
joinExpression :: Expression (Expression a) -> Expression a
joinExpression = \case
  ExpressionLeaf leaf -> leaf
  ExpressionAnd first rest -> ExpressionAnd (joinExpression first) (NE.map joinExpression rest)
  ExpressionOr first rest -> ExpressionOr (joinExpression first) (NE.map joinExpression rest)

-- | Every leaf, in the order the expression lists them.
expressionLeaves :: Expression a -> [a]
expressionLeaves = \case
  ExpressionLeaf leaf -> [leaf]
  ExpressionAnd first rest -> concatMap expressionLeaves (first : NE.toList rest)
  ExpressionOr first rest -> concatMap expressionLeaves (first : NE.toList rest)

-- | As SPDX spells it, with every operand that is itself joined in
-- parentheses, so that it reads back as it is.
renderExpression :: forall a. (a -> Text) -> Expression a -> Text
renderExpression renderLeaf =
  let parenthesised :: Expression a -> Text
      parenthesised compound = Text.concat ["(", renderExpression renderLeaf compound, ")"]
      operand :: Expression a -> Text
      operand = \case
        ExpressionLeaf leaf -> renderLeaf leaf
        compound@(ExpressionAnd _ _) -> parenthesised compound
        compound@(ExpressionOr _ _) -> parenthesised compound
      joinedBy :: Text -> Expression a -> NonEmpty (Expression a) -> Text
      joinedBy operator first rest = Text.intercalate (Text.concat [" ", operator, " "]) (map operand (first : NE.toList rest))
   in \case
        ExpressionLeaf leaf -> renderLeaf leaf
        ExpressionAnd first rest -> joinedBy "AND" first rest
        ExpressionOr first rest -> joinedBy "OR" first rest

-- | Why text is not a license expression.
data LicenseExpressionError
  = LicenseExpressionErrorCharacter !Char
  | LicenseExpressionErrorTrailing
  | LicenseExpressionErrorMissingLicense
  | LicenseExpressionErrorUnclosed
  deriving (Show, Eq)

data Token
  = TokenId !Text
  | TokenAnd
  | TokenOr
  | TokenWith
  | TokenOpen
  | TokenClose
  deriving (Eq)

-- [check:ref GoldenLicenseExpressions]
{-# ANN parseLicenseExpression ("DisableMutations" :: String) #-}

-- | An SPDX license expression, as a Cargo manifest's license field holds
-- one, with a slash between licenses read as OR, as Cargo once had them.
-- A license with an exception is one license, which licensure may know.
parseLicenseExpression :: Text -> Either LicenseExpressionError (Expression LicenseName)
parseLicenseExpression input = do
  tokens <- tokenize input
  (expression, rest) <- orExpression tokens
  case rest of
    [] -> Right expression
    _ : _ -> Left LicenseExpressionErrorTrailing

-- [check:ref GoldenLicenseExpressions]
{-# ANN tokenize ("DisableMutations" :: String) #-}
tokenize :: Text -> Either LicenseExpressionError [Token]
tokenize input =
  let isIdChar :: Char -> Bool
      isIdChar c = isAlphaNum c || c `elem` ("-.+:_" :: String)
      go :: Text -> Either LicenseExpressionError [Token]
      go rest = case Text.uncons rest of
        Nothing -> Right []
        Just (c, more)
          | c == ' ' || c == '\t' || c == '\n' -> go more
          | c == '(' -> (TokenOpen :) <$> go more
          | c == ')' -> (TokenClose :) <$> go more
          | c == '/' -> (TokenOr :) <$> go more
          | otherwise ->
              let (word, after) = Text.span isIdChar rest
                  token = case word of
                    "AND" -> TokenAnd
                    "OR" -> TokenOr
                    "WITH" -> TokenWith
                    _ -> TokenId word
               in if Text.null word
                    then Left (LicenseExpressionErrorCharacter c)
                    else (token :) <$> go after
   in go input

type Parser b = [Token] -> Either LicenseExpressionError (b, [Token])

-- [check:ref GoldenLicenseExpressions]
{-# ANN orExpression ("DisableMutations" :: String) #-}
orExpression :: Parser (Expression LicenseName)
orExpression = joined TokenOr ExpressionOr andExpression

-- [check:ref GoldenLicenseExpressions]
{-# ANN andExpression ("DisableMutations" :: String) #-}
andExpression :: Parser (Expression LicenseName)
andExpression = joined TokenAnd ExpressionAnd withExpression

-- [check:ref GoldenLicenseExpressions]
{-# ANN joined ("DisableMutations" :: String) #-}
joined :: Token -> (Expression LicenseName -> NonEmpty (Expression LicenseName) -> Expression LicenseName) -> Parser (Expression LicenseName) -> Parser (Expression LicenseName)
joined operator join operandParser tokens = do
  (first, rest) <- operandParser tokens
  let more :: Parser [Expression LicenseName]
      more = \case
        token : after
          | token == operator -> do
              (operand, rest') <- operandParser after
              (operands, rest'') <- more rest'
              pure (operand : operands, rest'')
        other -> Right ([], other)
  (operands, rest') <- more rest
  pure $ case operands of
    [] -> (first, rest')
    second : others -> (join first (second :| others), rest')

-- [check:ref GoldenLicenseExpressions]
{-# ANN withExpression ("DisableMutations" :: String) #-}
withExpression :: Parser (Expression LicenseName)
withExpression = \case
  TokenId license : TokenWith : TokenId exception : rest -> Right (ExpressionLeaf (parseLicenseName (Text.unwords [license, "WITH", exception])), rest)
  TokenId license : rest -> Right (ExpressionLeaf (parseLicenseName license), rest)
  TokenOpen : rest -> do
    (expression, rest') <- orExpression rest
    case rest' of
      TokenClose : after -> Right (expression, after)
      _ -> Left LicenseExpressionErrorUnclosed
  _ -> Left LicenseExpressionErrorMissingLicense

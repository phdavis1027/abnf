{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-|
Module      : Text.ABNF.Document.Parser
Description : Tools to parse ABNF into a Document
Copyright   : (c) Martin Zeller, 2016
License     : BSD2
Maintainer  : Martin Zeller <mz.bremerhaven@gmail.com>
Stability   : experimental
Portability : non-portable

This module takes a canonicalized rule to parse a document described by it.
You use the function 'generateParser' to generate an attoparsec parser.
-}

module Text.ABNF.Document.Parser where

import Control.Applicative (liftA2, (<|>), many)
import Control.Monad (join, mzero)
import Data.Char (chr)
import Data.Foldable (asum)
import Data.Monoid ((<>))

import qualified Data.Text as T
import Data.Attoparsec.Text

import Text.ABNF.ABNF.Types
import Text.ABNF.Document.Types

-- | Convenience function to directly parse a 'Document'
parseDocument :: Rule 'Canonical                 -- ^ 'Rule' to parse against
              -> T.Text                          -- ^ 'Text' to parse
              -> Either String (Document T.Text) -- ^ Return a 'String'
                                                 -- describing the error or the
                                                 -- successfully parsed
                                                 -- 'Document'.
                                                 --
                                                 -- The format of the 'String'
                                                 -- is as returned by
                                                 -- <https://hackage.haskell.org/package/attoparsec attoparsec>.
parseDocument = parseOnly . generateParser

-- | Generate an <https://hackage.haskell.org/package/attoparsec attoparsec> parser
generateParser :: Rule 'Canonical -> Parser (Document T.Text)
generateParser = parseRule

parseRule :: Rule 'Canonical -> Parser (Document T.Text)
parseRule (Rule ident _ spec) = Document ident <$> parseSumSpec spec <?> "Rule"

parseSumSpec :: SumSpec 'Canonical -> Parser [Content T.Text]
parseSumSpec (SumSpec prodspecs) = asum (map parseProdSpec prodspecs) <?> "Sum"

parseProdSpec :: ProductSpec 'Canonical -> Parser [Content T.Text]
parseProdSpec (ProductSpec reps) =
    join <$> (sequence $ map parseRepetition reps) <?> "Product"

parseRepetition :: Repetition 'Canonical -> Parser [Content T.Text]
-- Single element (no repeat)
parseRepetition (RepetitionSingle elem) = parseElem elem
-- any number of times
parseRepetition (RepetitionRep (Repeat 0 Nothing) elem) =
    join <$> (many $ parseElem elem)
-- Zero times
parseRepetition (RepetitionRep (Repeat 0 (Just 0)) _) = pure []
-- Less than n times (note: semantics changed - n is upper bound offset)
parseRepetition (RepetitionRep (Repeat 0 (Just n)) elem) = do
    el <- (Just <$> parseElem elem) <|> pure Nothing
    case el of
      Just el' -> liftA2 (++) (pure el')
                    (parseRepetition (RepetitionRep (Repeat 0 (Just (n-1))) elem))
      Nothing -> pure []
-- Between lower and lower+upper times
parseRepetition (RepetitionRep (Repeat n (Just m)) elem) | n > 0 =
    liftA2 (++) (parseElem elem)
                (parseRepetition (RepetitionRep (Repeat (n-1) (Just m)) elem))
-- At least n times
parseRepetition (RepetitionRep (Repeat n x) elem) =
    liftA2 (++) (parseElem elem)
                (parseRepetition (RepetitionRep (Repeat (n-1) x) elem))

parseElem :: Element 'Canonical -> Parser [Content T.Text]
parseElem (RuleElement rule) = toList . NonTerminal <$> parseRule rule <?> "Rule element"
parseElem (RuleElement' ruleName) = fail . T.unpack $ "Unknown rule: " <> ruleName
parseElem (GroupElement (Group spec)) = parseSumSpec spec <?> "Group element"
parseElem (LiteralElement lit) = parseLiteral lit <?> "Literal element"

parseLiteral :: Literal -> Parser [Content T.Text]
parseLiteral (CharLit lit) = toList . Terminal <$> asciiCI lit <?> "String literal"
parseLiteral (NumLit lit) = toList . Terminal <$> parseNumLit lit

parseNumLit :: NumLit -> Parser T.Text
parseNumLit (IntLit ints) = (T.pack <$> (sequence (char . chr <$> ints)) <?> "Int-defined character")
parseNumLit (RangeLit x1 x2) = T.pack . toList <$> (oneOf $ chr <$> [x1..x2]) <?> "Range literal"

toList :: a -> [a]
toList = pure

oneOf :: String -> Parser Char
oneOf = foldr (<|>) mzero . fmap char

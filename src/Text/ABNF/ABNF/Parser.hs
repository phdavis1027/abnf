{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-|
Module      : Text.ABNF.ABNF.Parser
Description : ABNF Parser
Copyright   : (c) Martin Zeller, 2016
License     : BSD2
Maintainer  : Martin Zeller <mz.bremerhaven@gmail.com>
Stability   : experimental
Portability : portable

This module provides facilities to parse ABNF documents.
To parse documents using ABNF, see "Text.ABNF.Document.Parser"

The parser you will most likely be interested in is 'rulelist'
-}
module Text.ABNF.ABNF.Parser where

import Prelude hiding (repeat)

import Data.Char (ord, isHexDigit, digitToInt)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Void (Void)
import Numeric (readInt)
import Numeric.Natural (Natural)
import GHC.Natural (minusNaturalMaybe)
import Text.Megaparsec
import Text.Megaparsec.Char

import Text.ABNF.ABNF.Types

type Parser = Parsec Void Text

-- Helper to convert crlf from Text to String for compatibility
crlf' :: Parser String
crlf' = crlf *> pure "\r\n"

identifier :: Parser Text.Text
identifier = Text.pack <$> do
    firstChar <- letterChar
    otherChars <- many $ alphaNumChar <|> char '-'
    pure (firstChar:otherChars)

-- | Convencience function to directly parse a list of rules.
-- This is equivalent to
--
-- @
-- 'parse' 'rulelist'
-- @
parseABNF :: String -> Text -> Either (ParseErrorBundle Text Void) [Rule ('Parsed 'Raw)]
parseABNF = parse rulelist

-- | The main parser, which parses a list of 'Rule's.
rulelist :: Parser [Rule ('Parsed 'Raw)]
rulelist = catMaybes <$> (some $ Just <$> rule <|> (many wsp *> c_nl *> pure Nothing))

rule :: Parser (Rule ('Parsed 'Raw))
rule = Rule <$> identifier
            <*> defined_as
            <*> elements
            <* c_nl

defined_as :: Parser DefinedAs
defined_as = many c_wsp *> ((try (string "=/") *> pure Adds)
                         <|> try (string "=")  *> pure Equals) <* many c_wsp

elements :: Parser (SumSpec ('Parsed 'Raw))
elements = alternation <* many wsp

c_wsp :: Parser String
c_wsp = sequence [wsp] <|> (try $ do
    newl <- c_nl
    white <- wsp
    pure $ newl ++ [white])

c_nl :: Parser String
c_nl = comment <|> crlf'

comment :: Parser String
comment = char ';' *> many (wsp <|> vchar) <* crlf'

alternation :: Parser (SumSpec ('Parsed 'Raw))
alternation = (do
    first <- concatenation
    rest <- many (try (many c_wsp *> char '/') *> many c_wsp *> concatenation)
    pure . SumSpec $ first:rest) <?> "alternation"

concatenation :: Parser (ProductSpec ('Parsed 'Raw))
concatenation = (do
    first <- repetition
    rest <- many (try $ some c_wsp *> repetition)
    pure . ProductSpec $ first:rest) <?> "concatenation"

repetition :: Parser (Repetition ('Parsed 'Raw))
repetition = try optional <|> try withRepeat <|> withoutRepeat
    where
        withRepeat = RepetitionRep <$> repeat <*> element
        withoutRepeat = RepetitionSingle <$> element
        optional = do
            grp <- option_
            pure $ RepetitionRep (Repeat 0 (Just 1)) (GroupElement grp)

repeat :: Parser Repeat
repeat = try asteriskNumbers <|> try singleNumber
    where
        singleNumber = do
            n <- (read <$> some digitChar) :: Parser Natural
            pure $ Repeat 1 (Just (n - 1))
        asteriskNumbers = do
            firstNumber <- option 0 ((read <$> some digitChar) :: Parser Natural)
            char '*'
            secondNumber <- optional ((read <$> some digitChar) :: Parser Natural)
            case secondNumber of
                Nothing -> pure $ Repeat firstNumber Nothing
                Just m -> case minusNaturalMaybe m firstNumber of
                    Nothing -> fail "Invalid ABNF: upper bound must be >= lower bound"
                    Just diff -> pure $ Repeat firstNumber (Just diff)

element :: Parser (Element ('Parsed 'Raw))
element = RuleElement' <$> identifier
      <|> GroupElement <$> group
      <|> LiteralElement <$> literal

group :: Parser (Group ('Parsed 'Raw))
group = Group <$>
    (char '(' *> many c_wsp *> alternation <* many c_wsp <* char ')')

option_ :: Parser (Group ('Parsed 'Raw))
option_ = Group <$>
    (char '[' *> many c_wsp *> alternation <* many c_wsp <* char ']')

literal :: Parser Literal
literal = CharLit <$> char_val <|> NumLit <$> num_val <|> CharLit <$> prose_val

char_val :: Parser Text.Text
char_val = Text.pack <$> (char '"' *> many schar <* char '"')
    where
        schar = satisfy (\c -> ord c >= 0x20 && ord c <= 0x21
                            || ord c >= 0x23 && ord c <= 0x7E)

num_val :: Parser NumLit
num_val = char '%' *> (bin_val <|> dec_val <|> hex_val)

{-# WARNING bin_val "readBinInt is unsafe" #-}
bin_val :: Parser NumLit
bin_val = num_val' 'b' binInt
    where
        readBinInt :: String -> Int
        readBinInt = fst . head . readInt 2
            (`elem` ['0', '1'])
            digitToInt
        binInt = readBinInt <$> many (char '0' <|> char '1')

dec_val :: Parser NumLit
dec_val = num_val' 'd' readInt
    where
        readInt :: Parser Int
        readInt = read <$> some digitChar

{-# WARNING hex_val "readHexInt is unsafe" #-}
hex_val :: Parser NumLit
hex_val = num_val' 'x' hexInt
    where
        readHexInt :: String -> Int
        readHexInt = fst . head . readInt 16 isHexDigit digitToInt
        hexInt = readHexInt <$> many hexDigitChar

num_val' :: Char -> Parser Int -> Parser NumLit
num_val' c hexInt = do
    char c
    digits <- hexInt
    intLit digits <|> rangeLit digits <|> pure (IntLit [digits])
    where
        intLit' :: Parser [Int]
        intLit' = some $ char '.' *> hexInt

        intLit first = do
            rest <- intLit'
            pure $ IntLit (first:rest)

        rangeLit :: Int -> Parser NumLit
        rangeLit startRange = do
            char '-'
            endRange <- hexInt
            pure $ RangeLit startRange endRange

        --readHexInt :: String -> Int
        --readHexInt = fst . head . readInt 16 isHexDigit digitToInt
        --hexInt = readHexInt <$> many hexDigitChar

prose_val :: Parser Text.Text
prose_val = Text.pack <$> (char '<' *> many pchar <* char '>')
    where
        pchar = satisfy (\c -> ord c >= 0x20 && ord c <= 0x3D
                            || ord c >= 0x3F && ord c <= 0x7E)

vchar :: Parser Char
vchar = satisfy (\c -> ord c >= 0x21 && ord c <= 0x7E)

wsp :: Parser Char
wsp = char ' ' <|> char '\t'

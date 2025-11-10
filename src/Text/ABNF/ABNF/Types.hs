{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}
{-|
Module      : Text.ABNF.ABNF.Types
Description : Types used by the parser
Copyright   : (c) Martin Zeller, 2016
License     : BSD2
Maintainer  : Martin Zeller <mz.bremerhaven@gmail.com>
Stability   : experimental
Portability : portable

These types are used by the parser and are loosely modeled after the ABNF
privded in <https://tools.ietf.org/html/rfc5234#section-4 RFC 5234>
-}
module Text.ABNF.ABNF.Types where

import qualified Data.Text as Text

-- | Parsed stage variants
data ParsedStage = Raw | Dedup

-- | Normalization steps for CFG conversion
data CFGStage = OptionElimination | RepetitionElimination

-- | Pipeline stages for ABNF processing
data Stage = Parsed ParsedStage | Canonical | CFG CFGStage

-- | Stages that support optional elements
class SupportsOptions (stage :: Stage)
instance SupportsOptions ('Parsed parsedStage)
instance SupportsOptions 'Canonical

-- | A 'Rule' represents a single entry in your ABNF. It could, for example,
-- look like this:
--
-- @
-- CRLF = %x0D.0A
-- @
data Rule (stage :: Stage) where
    Rule :: Text.Text -> DefinedAs -> SumSpec stage -> Rule stage

deriving instance Show (Rule stage)
deriving instance Eq (Rule stage)

data SumSpec (stage :: Stage) where
    SumSpec :: [ProductSpec stage] -> SumSpec stage

deriving instance Show (SumSpec stage)
deriving instance Eq (SumSpec stage)

data ProductSpec (stage :: Stage) where
    ProductSpec :: [Repetition stage] -> ProductSpec stage

deriving instance Show (ProductSpec stage)
deriving instance Eq (ProductSpec stage)

data Repetition (stage :: Stage) where
    Repetition :: Repeat -> Element stage -> Repetition stage

deriving instance Show (Repetition stage)
deriving instance Eq (Repetition stage)

data Repeat = Repeat Int (Maybe Int)
    deriving (Show, Eq)

data Element  (stage :: Stage) where
    RuleElement'   :: Text.Text -> Element stage
    LiteralElement :: Literal -> Element stage
    GroupElement   :: Group stage -> Element stage
    OptionElement  :: SupportsOptions stage => Group stage -> Element stage
    RuleElement    :: Rule 'Canonical -> Element 'Canonical
    EmptyElement   :: Element ('CFG cfgStage)

deriving instance Show (Element stage)
deriving instance Eq (Element stage)

data Group (stage :: Stage) where
    Group :: SumSpec stage -> Group stage

deriving instance Show (Group stage)
deriving instance Eq (Group stage)

data Literal = CharLit Text.Text | NumLit NumLit
    deriving (Show, Eq)

data NumLit = IntLit [Int]
            | RangeLit Int Int
            deriving (Show, Eq)

data DefinedAs = Equals | Adds
    deriving (Show, Eq)

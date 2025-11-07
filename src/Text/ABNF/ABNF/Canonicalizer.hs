{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
{-|
Module      : Text.ABNF.ABNF.Canonicalizer
Description : Canonicalize a list of rules
Copyright   : (c) Martin Zeller, 2016
License     : BSD2
Maintainer  : Martin Zeller <mz.bremerhaven@gmail.com>
Stability   : experimental
Portability : non-portable
-}

module Text.ABNF.ABNF.Canonicalizer (canonicalizeRules, dedupNonterminals) where

import Data.List (partition)
import Data.Monoid ((<>))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

import Text.ABNF.ABNF.Types
import Data.IntSet (isSubsetOf)
import System.Console.GetOpt (OptDescr(Option))

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- | Canonicalize a list of 'Rule's, leaving only a single 'Rule'.
canonicalizeRules :: Text.Text       -- ^ The main, or top-level, 'Rule'
                  -> [Rule 'Parsed]  -- ^ List of 'Rule's to canonicalize
                  -> Maybe (Rule 'Canonical) -- ^ The operation may fail for a number of
                                -- reasons, for example, because the main 'Rule'
                                -- does not exist
canonicalizeRules mainRuleIdent rules = do
    dedup <- dedupNonterminals rules
    mainRule <- Map.lookup mainRuleIdent dedup
    pure $ inlineRulesRule dedup mainRule --TODO: Catch missing rules here

-- ruleMapToCFG :: Text.Text -> RuleMap -> RuleMap
-- ruleMapToCFG startSymbol rules = _

dedupNonterminals :: [Rule 'Parsed] -> Maybe (RuleMap 'Parsed)
dedupNonterminals rules =
    let (adds, defs) = partition isAdd rules
        ruleMap = foldr (\rule@(Rule ident _ _) curMap ->
                            Map.insert ident rule curMap)
                        Map.empty
                        defs
        
    in foldr addWithCheck (Just ruleMap) adds   
    where
        isAdd (Rule _ Equals _) = False
        isAdd (Rule _ Adds _) = True

        addWithCheck :: Rule 'Parsed -> Maybe (RuleMap 'Parsed) -> Maybe (RuleMap 'Parsed)
        addWithCheck _ Nothing = Nothing
        addWithCheck rule@(Rule ident _ _) (Just curMap)
            | (Just _, new) <- step = Just new
            | (Nothing, _) <- step = Nothing
            where
                step = Map.insertLookupWithKey
                            (\_ newVal oldVal -> mergeRules oldVal newVal)
                            ident
                            rule
                            curMap

mergeRules :: Rule 'Parsed -> Rule 'Parsed -> Rule 'Parsed
mergeRules (Rule ident Equals left) (Rule ident2 Adds right)
  | ident == ident2 = Rule ident Equals
    ( SumSpec [ ProductSpec [ Repetition (Repeat 1 (Just 1))
                                (GroupElement (Group left))
                            ]
              , ProductSpec [ Repetition (Repeat 1 (Just 1))
                                (GroupElement (Group right))
                            ]
              ]
    )
  -- TODO: Print location of error
  | otherwise = error . Text.unpack
      $  "Error while canonicalizing ABNF: Rule " <> ident
      <> " appended (=/) without ever assigning(=)"
mergeRules _ _ = error "Bug in ABNF canonicalizer (mergeRules)!"

inlineRulesRule :: RuleMap 'Parsed -> Rule 'Parsed -> Rule 'Canonical
inlineRulesRule rulemap (Rule ident def spec) =
    Rule ident def (inlineRulesSumSpec rulemap spec)

inlineRulesSumSpec :: RuleMap 'Parsed -> SumSpec 'Parsed -> SumSpec 'Canonical
inlineRulesSumSpec rulemap (SumSpec specs) =
    SumSpec $ inlineRulesProdSpec rulemap <$> specs

inlineRulesProdSpec :: RuleMap 'Parsed -> ProductSpec 'Parsed -> ProductSpec 'Canonical
inlineRulesProdSpec rulemap (ProductSpec reps) =
    ProductSpec $ inlineRulesRepetition rulemap <$> reps

inlineRulesRepetition :: RuleMap 'Parsed -> Repetition 'Parsed -> Repetition 'Canonical
inlineRulesRepetition rulemap (Repetition rep elem) =
    Repetition rep $ inlineRulesElement rulemap elem

inlineRulesElement :: RuleMap 'Parsed -> Element 'Parsed -> Element 'Canonical
inlineRulesElement rulemap (RuleElement' ruleName) =
    let rule = Map.lookup ruleName rulemap
    in  maybe (RuleElement' ruleName) (RuleElement . inlineRulesRule rulemap) rule
inlineRulesElement rulemap (GroupElement grp) =
    GroupElement $ inlineRulesGroup rulemap grp
inlineRulesElement rulemap (OptionElement grp) =
    OptionElement $ inlineRulesGroup rulemap grp
inlineRulesElement _ (LiteralElement lit) = LiteralElement lit

inlineRulesGroup :: RuleMap 'Parsed -> Group 'Parsed -> Group 'Canonical
inlineRulesGroup rulemap (Group sumspec) = Group (inlineRulesSumSpec rulemap sumspec)

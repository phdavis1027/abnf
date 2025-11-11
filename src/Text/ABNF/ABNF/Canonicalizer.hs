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
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

import Text.ABNF.ABNF.Types

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- | Canonicalize a list of 'Rule's, leaving only a single 'Rule'.
canonicalizeRules :: Text.Text       -- ^ The main, or top-level, 'Rule'
                  -> [Rule ('Parsed 'Raw)]  -- ^ List of 'Rule's to canonicalize
                  -> Maybe (Rule 'Canonical) -- ^ The operation may fail for a number of
                                             -- reasons, for example, because the main 'Rule'
                                             -- does not exist
canonicalizeRules mainRuleIdent rules = do
    dedup <- dedupNonterminals rules
    mainRule <- Map.lookup mainRuleIdent dedup
    pure $ inlineRulesRule dedup mainRule --TODO: Catch missing rules here

dedupNonterminals :: [Rule ('Parsed 'Raw)] -> Maybe (RuleMap ('Parsed 'Dedup))
dedupNonterminals rules =
    let (adds, defs) = partition isAdd rules
        ruleMap = foldr (\rule curMap ->
                            case promoteRule rule of
                                Just r@(Rule ident _ _) -> Map.insert ident r curMap
                                Nothing -> curMap)
                        Map.empty
                        defs

    in foldr addWithCheck (Just ruleMap) adds
    where
        isAdd (Rule _ Equals _) = False
        isAdd (Rule _ Adds _) = True

        -- Promote a Raw rule with Equals to Dedup (it's already deduplicated)
        promoteRule :: Rule ('Parsed 'Raw) -> Maybe (Rule ('Parsed 'Dedup))
        promoteRule (Rule ident Equals spec) = Just $ Rule ident Equals (promoteSumSpec spec)
        promoteRule _ = Nothing

        promoteSumSpec :: SumSpec ('Parsed 'Raw) -> SumSpec ('Parsed 'Dedup)
        promoteSumSpec (SumSpec prods) = SumSpec (map promoteProductSpec prods)

        promoteProductSpec :: ProductSpec ('Parsed 'Raw) -> ProductSpec ('Parsed 'Dedup)
        promoteProductSpec (ProductSpec reps) = ProductSpec (map promoteRepetition reps)

        promoteRepetition :: Repetition ('Parsed 'Raw) -> Repetition ('Parsed 'Dedup)
        promoteRepetition (RepetitionRep rep elem) = RepetitionRep rep (promoteElement elem)
        promoteRepetition (RepetitionSingle elem) = RepetitionSingle (promoteElement elem)

        promoteElement :: Element ('Parsed 'Raw) -> Element ('Parsed 'Dedup)
        promoteElement (RuleElement' name) = RuleElement' name
        promoteElement (LiteralElement lit) = LiteralElement lit
        promoteElement (GroupElement grp) = GroupElement (promoteGroup grp)

        promoteGroup :: Group ('Parsed 'Raw) -> Group ('Parsed 'Dedup)
        promoteGroup (Group spec) = Group (promoteSumSpec spec)

        addWithCheck :: Rule ('Parsed 'Raw) -> Maybe (RuleMap ('Parsed 'Dedup)) -> Maybe (RuleMap ('Parsed 'Dedup))
        addWithCheck _ Nothing = Nothing
        addWithCheck rule@(Rule ident _ _) (Just curMap) =
            case Map.lookup ident curMap of
                Nothing -> Nothing  -- Error: trying to add without an existing definition
                Just oldRule -> Just $ Map.insert ident (mergeRules oldRule rule) curMap

mergeRules :: Rule ('Parsed 'Dedup) -> Rule ('Parsed 'Raw) -> Rule ('Parsed 'Dedup)
mergeRules (Rule ident Equals left) (Rule ident2 Adds right)
  | ident == ident2 = Rule ident Equals
    ( SumSpec [ ProductSpec [ RepetitionRep (Repeat 1 (Just 0))
                                (GroupElement (Group left))
                            ]
              , ProductSpec [ RepetitionRep (Repeat 1 (Just 0))
                                (GroupElement (Group (promoteSumSpec right)))
                            ]
              ]
    )
  -- TODO: Print location of error
  | otherwise = error . Text.unpack
      $  "Error while canonicalizing ABNF: Rule " <> ident
      <> " appended (=/) without ever assigning(=)"
  where
    promoteSumSpec :: SumSpec ('Parsed 'Raw) -> SumSpec ('Parsed 'Dedup)
    promoteSumSpec (SumSpec prods) = SumSpec (map promoteProductSpec prods)

    promoteProductSpec :: ProductSpec ('Parsed 'Raw) -> ProductSpec ('Parsed 'Dedup)
    promoteProductSpec (ProductSpec reps) = ProductSpec (map promoteRepetition reps)

    promoteRepetition :: Repetition ('Parsed 'Raw) -> Repetition ('Parsed 'Dedup)
    promoteRepetition (RepetitionRep rep elem) = RepetitionRep rep (promoteElement elem)
    promoteRepetition (RepetitionSingle elem) = RepetitionSingle (promoteElement elem)

    promoteElement :: Element ('Parsed 'Raw) -> Element ('Parsed 'Dedup)
    promoteElement (RuleElement' name) = RuleElement' name
    promoteElement (LiteralElement lit) = LiteralElement lit
    promoteElement (GroupElement grp) = GroupElement (promoteGroup grp)

    promoteGroup :: Group ('Parsed 'Raw) -> Group ('Parsed 'Dedup)
    promoteGroup (Group spec) = Group (promoteSumSpec spec)
mergeRules _ _ = error "Bug in ABNF canonicalizer (mergeRules)!"

inlineRulesRule :: RuleMap ('Parsed 'Dedup) -> Rule ('Parsed 'Dedup) -> Rule 'Canonical
inlineRulesRule rulemap (Rule ident def spec) =
    Rule ident def (inlineRulesSumSpec rulemap spec)

inlineRulesSumSpec :: RuleMap ('Parsed 'Dedup) -> SumSpec ('Parsed 'Dedup) -> SumSpec 'Canonical
inlineRulesSumSpec rulemap (SumSpec specs) =
    SumSpec $ inlineRulesProdSpec rulemap <$> specs

inlineRulesProdSpec :: RuleMap ('Parsed 'Dedup) -> ProductSpec ('Parsed 'Dedup) -> ProductSpec 'Canonical
inlineRulesProdSpec rulemap (ProductSpec reps) =
    ProductSpec $ inlineRulesRepetition rulemap <$> reps

inlineRulesRepetition :: RuleMap ('Parsed 'Dedup) -> Repetition ('Parsed 'Dedup) -> Repetition 'Canonical
inlineRulesRepetition rulemap (RepetitionRep rep elem) =
    RepetitionRep rep $ inlineRulesElement rulemap elem
inlineRulesRepetition rulemap (RepetitionSingle elem) =
    RepetitionSingle $ inlineRulesElement rulemap elem

inlineRulesElement :: RuleMap ('Parsed 'Dedup) -> Element ('Parsed 'Dedup) -> Element 'Canonical
inlineRulesElement rulemap (RuleElement' ruleName) =
    let rule = Map.lookup ruleName rulemap
    in  maybe (RuleElement' ruleName) (RuleElement . inlineRulesRule rulemap) rule
inlineRulesElement rulemap (GroupElement grp) =
    GroupElement $ inlineRulesGroup rulemap grp
inlineRulesElement _ (LiteralElement lit) = LiteralElement lit

inlineRulesGroup :: RuleMap ('Parsed 'Dedup) -> Group ('Parsed 'Dedup) -> Group 'Canonical
inlineRulesGroup rulemap (Group sumspec) = Group (inlineRulesSumSpec rulemap sumspec)

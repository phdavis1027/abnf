{-# LANGUAGE OverloadedStrings #-}
{-|
Module      : Text.ABNF.ABNF.Canonicalizer
Description : Canonicalize a list of rules
Copyright   : (c) Martin Zeller, 2016
License     : BSD2
Maintainer  : Martin Zeller <mz.bremerhaven@gmail.com>
Stability   : experimental
Portability : non-portable
-}

module Text.ABNF.ABNF.Canonicalizer (canonicalizeRules) where

import Data.List (partition)
import Data.Monoid ((<>))
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

import Text.ABNF.ABNF.Types
import Data.IntSet (isSubsetOf)
import System.Console.GetOpt (OptDescr(Option))

type RuleMap = Map.Map Text.Text Rule

-- | Canonicalize a list of 'Rule's, leaving only a single 'Rule'.
canonicalizeRules :: Text.Text  -- ^ The main, or top-level, 'Rule'
                  -> [Rule]     -- ^ List of 'Rule's to canonicalize
                  -> Maybe Rule -- ^ The operation may fail for a number of
                                -- reasons, for example, because the main 'Rule'
                                -- does not exist
canonicalizeRules mainRuleIdent rules = do
    let (defs, adds) = partition isAdd rules
        ruleMap  = foldr (\rule@(Rule ident _ _) curMap ->
                              Map.insert ident rule curMap)
                         Map.empty
                         defs
        ruleMap' = foldr (\rule@(Rule ident _ _) curMap -> -- In well-formed ABNF,
                                                           -- `adds` keys are a subset 
                                                           -- of `defs` keys
                              Map.insertWith mergeRules ident rule curMap)
                         ruleMap
                         adds
        -- At this stage, we know that each LHS is unique 
        -- TODO(phdavis1027@gmail.com):
        -- Properties we need to test:
        -- - Every LHS is unique
        -- - Every DefinedAs is Equals
        -- - SumSpec only has one constructor, so that 's fine
        -- - ProductSpec only has one constructor, so that's also fine TODO: Prove this is true
        -- - All Repetition instances have the form `Repetition (Repeat 1 (Just 1))`
        -- - Element instances:
        --      - can't be Optional (expand to new non-terminal)
        --          - already remove in inlineRulesElement
        --      - can't be groups (expand to new non-terminal)
        --          - allow duplication probably it saves search
        --          - already remove in inlineRulesElement
        --      - Literals are obviously fine (terminals)
        --      - RuleElement' is fine (non-terminals)
        --          - removed during canonicalization, assuming no missing rule names,
        --          this is another property we should test
        --      - RuleElement is not fine,
        --      or at least overcomplicated (i think think this is introduced during canonicalization, 
        --                                  since Parser.hs doesn't define a parser for it. therefore, 
        --                                  we can just remove all of these elements and put them in a map)
    mainRule <- Map.lookup mainRuleIdent ruleMap'
    pure $ inlineRulesRule ruleMap' mainRule --TODO: Catch missing rules here
    where
        isAdd (Rule _ Equals _) = False
        isAdd (Rule _ Adds _) = True

mergeRules :: Rule -> Rule -> Rule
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

inlineRulesRule :: RuleMap -> Rule -> Rule
inlineRulesRule rulemap (Rule ident def spec) =
    Rule ident def (inlineRulesSumSpec rulemap spec)

inlineRulesSumSpec :: RuleMap -> SumSpec -> SumSpec
inlineRulesSumSpec rulemap (SumSpec specs) =
    SumSpec $ inlineRulesProdSpec rulemap <$> specs

inlineRulesProdSpec :: RuleMap -> ProductSpec -> ProductSpec
inlineRulesProdSpec rulemap (ProductSpec reps) =
    ProductSpec $ inlineRulesRepetition rulemap <$> reps

inlineRulesRepetition :: RuleMap -> Repetition -> Repetition
inlineRulesRepetition rulemap (Repetition rep elem) =
    Repetition rep $ inlineRulesElement rulemap elem

inlineRulesElement :: RuleMap -> Element -> Element
inlineRulesElement rulemap oldrule@(RuleElement' ruleName) =
    let rule = Map.lookup ruleName rulemap
    in  maybe oldrule (RuleElement . inlineRulesRule rulemap) rule
inlineRulesElement rulemap (GroupElement grp) =
    GroupElement $ inlineRulesGroup rulemap grp
inlineRulesElement rulemap (OptionElement grp) =
    OptionElement $ inlineRulesGroup rulemap grp
inlineRulesElement _ old = old

inlineRulesGroup :: RuleMap -> Group -> Group
inlineRulesGroup rulemap (Group sumspec) = Group (inlineRulesSumSpec rulemap sumspec)

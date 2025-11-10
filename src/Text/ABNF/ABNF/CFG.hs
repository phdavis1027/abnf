{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Text.ABNF.ABNF.CFG where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Text.ABNF.ABNF.Types

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- Normalize rules by converting options to eta-options
-- OptionElement in Repetition (Repeat 1 (Just 1)) becomes
-- GroupElement in Repetition (Repeat 0 (Just 1))
normalizeRules :: RuleMap ('Parsed 'Dedup) -> RuleMap ('CFG 'OptionElimination)
normalizeRules = fmap normalizeRule

normalizeRule :: Rule ('Parsed 'Dedup) -> Rule ('CFG 'OptionElimination)
normalizeRule (Rule ident def spec) = Rule ident def (normalizeSumSpec spec)

normalizeSumSpec :: SumSpec ('Parsed 'Dedup) -> SumSpec ('CFG 'OptionElimination)
normalizeSumSpec (SumSpec prods) = SumSpec (map normalizeProductSpec prods)

normalizeProductSpec :: ProductSpec ('Parsed 'Dedup) -> ProductSpec ('CFG 'OptionElimination)
normalizeProductSpec (ProductSpec reps) = ProductSpec (map normalizeRepetition reps)

-- Eta-option conversion: Repetition (Repeat 1 (Just 1)) (OptionElement g)
-- becomes Repetition (Repeat 0 (Just 1)) (GroupElement g)
normalizeRepetition :: Repetition ('Parsed 'Dedup) -> Repetition ('CFG 'OptionElimination)
normalizeRepetition (Repetition (Repeat 1 (Just 1)) (OptionElement grp)) =
    Repetition (Repeat 0 (Just 1)) (GroupElement (normalizeGroup grp))
normalizeRepetition (Repetition rep (OptionElement _)) =
    error $ "Invalid repetition context for OptionElement: " ++ show rep
           ++ ". OptionElements must be in Repetition (Repeat 1 (Just 1)) contexts."
normalizeRepetition (Repetition rep elem) =
    Repetition rep (normalizeElement elem)
  where
    -- Partial function: should never be called with OptionElement
    -- (handled above in normalizeRepetition)
    normalizeElement :: Element ('Parsed 'Dedup) -> Element ('CFG 'OptionElimination)
    normalizeElement (RuleElement' name) = RuleElement' name
    normalizeElement (LiteralElement lit) = LiteralElement lit
    normalizeElement (GroupElement grp) = GroupElement (normalizeGroup grp)
    normalizeElement (OptionElement _) =
        error "IMPOSSIBLE: OptionElement found in normalizeElement. All OptionElements should be handled by normalizeRepetition."

normalizeGroup :: Group ('Parsed 'Dedup) -> Group ('CFG 'OptionElimination)
normalizeGroup (Group spec) = Group (normalizeSumSpec spec)

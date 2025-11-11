{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Text.ABNF.ABNF.CFG where

import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Text.ABNF.ABNF.Types

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- | Placeholder for future CFG normalization steps
-- Currently no transformations are needed since optionals are now
-- represented as RepetitionRep (Repeat 0 (Just 1)) from the parser
normalizeRules :: RuleMap ('Parsed 'Dedup) -> RuleMap ('CFG 'RepetitionElimination)
normalizeRules = fmap normalizeRule

normalizeRule :: Rule ('Parsed 'Dedup) -> Rule ('CFG 'RepetitionElimination)
normalizeRule (Rule ident def spec) = Rule ident def (normalizeSumSpec spec)

normalizeSumSpec :: SumSpec ('Parsed 'Dedup) -> SumSpec ('CFG 'RepetitionElimination)
normalizeSumSpec (SumSpec prods) = SumSpec (map normalizeProductSpec prods)

normalizeProductSpec :: ProductSpec ('Parsed 'Dedup) -> ProductSpec ('CFG 'RepetitionElimination)
normalizeProductSpec (ProductSpec reps) = ProductSpec (map normalizeRepetition reps)

normalizeRepetition :: Repetition ('Parsed 'Dedup) -> Repetition ('CFG 'RepetitionElimination)
normalizeRepetition (RepetitionRep rep elem) =
    RepetitionRep rep (normalizeElement elem)
normalizeRepetition (RepetitionSingle elem) =
    RepetitionSingle (normalizeElement elem)

normalizeElement :: Element ('Parsed 'Dedup) -> Element ('CFG 'RepetitionElimination)
normalizeElement (RuleElement' name) = RuleElement' name
normalizeElement (LiteralElement lit) = LiteralElement lit
normalizeElement (GroupElement grp) = GroupElement (normalizeGroup grp)

normalizeGroup :: Group ('Parsed 'Dedup) -> Group ('CFG 'RepetitionElimination)
normalizeGroup (Group spec) = Group (normalizeSumSpec spec)

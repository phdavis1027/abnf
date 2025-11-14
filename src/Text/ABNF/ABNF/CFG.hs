{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GADTs #-}

module Text.ABNF.ABNF.CFG where

import Control.Monad.State
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Numeric.Natural (Natural)
import Text.ABNF.ABNF.Types

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- | State for tracking fresh names and new rules during normalization
data NormalizeState = NormalizeState
    { currentRule :: Text.Text
    , ruleCounters :: Map.Map Text.Text Natural  -- Per-rule counters
    , newRules :: RuleMap ('CFG 'RepetitionElimination)
    }

-- | Generate a fresh rule name and increment the counter
freshName :: State NormalizeState Text.Text
freshName = do
    st <- get
    let rule = currentRule st
    let n = Map.findWithDefault 0 rule (ruleCounters st)
    put $ st { ruleCounters = Map.insert rule (n + 1) (ruleCounters st) }
    return $ "_" <> rule <> "_rep" <> Text.pack (show n)

-- | Add a new rule to the state
addRule :: Text.Text -> Rule ('CFG 'RepetitionElimination) -> State NormalizeState ()
addRule name rule = do
    st <- get
    put $ st { newRules = Map.insert name rule (newRules st) }

-- | Normalize rules by eliminating all repetitions
-- All RepetitionRep instances are converted to RepetitionSingle with generated rules
normalizeRules :: RuleMap ('Parsed 'Dedup) -> RuleMap ('CFG 'RepetitionElimination)
normalizeRules inputRules =
    let initialState = NormalizeState { currentRule = "", ruleCounters = Map.empty, newRules = Map.empty }
        (normalizedRules, finalState) = runState (traverse normalizeRule inputRules) initialState
    in Map.union normalizedRules (newRules finalState)

normalizeRule :: Rule ('Parsed 'Dedup) -> State NormalizeState (Rule ('CFG 'RepetitionElimination))
normalizeRule (Rule ident def spec) = do
    modify $ \st -> st { currentRule = ident }  -- Set context for generated names
    normalizedSpec <- normalizeSumSpec spec
    return $ Rule ident def normalizedSpec

normalizeSumSpec :: SumSpec ('Parsed 'Dedup) -> State NormalizeState (SumSpec ('CFG 'RepetitionElimination))
normalizeSumSpec (SumSpec prods) = do
    normalizedProds <- mapM normalizeProductSpec prods
    return $ SumSpec normalizedProds

normalizeProductSpec :: ProductSpec ('Parsed 'Dedup) -> State NormalizeState (ProductSpec ('CFG 'RepetitionElimination))
normalizeProductSpec (ProductSpec []) = do
    -- Empty ProductSpec should become epsilon
    return $ ProductSpec [RepetitionSingle EmptyElement]
normalizeProductSpec (ProductSpec reps) = do
    normalizedReps <- concat <$> mapM normalizeRepetition reps
    return $ ProductSpec normalizedReps

normalizeRepetition :: Repetition ('Parsed 'Dedup) -> State NormalizeState [Repetition ('CFG 'RepetitionElimination)]
normalizeRepetition (RepetitionSingle elem) = do
    normalizedElem <- normalizeElement elem
    return [RepetitionSingle normalizedElem]

-- Exactly N times: Repeat n (Just 0) -> n copies
-- Special case: exactly 0 times = empty
normalizeRepetition (RepetitionRep (Repeat 0 (Just 0)) _elem) = do
    return [RepetitionSingle EmptyElement]

normalizeRepetition (RepetitionRep (Repeat n (Just 0)) elem) = do
    normalizedElem <- normalizeElement elem
    return $ replicate (fromIntegral n) (RepetitionSingle normalizedElem)

-- Optional: Repeat 0 (Just 1) -> elem | empty
normalizeRepetition (RepetitionRep (Repeat 0 (Just 1)) elem) = do
    normalizedElem <- normalizeElement elem
    name <- freshName
    let rule = Rule name Equals $ SumSpec
            [ ProductSpec [RepetitionSingle normalizedElem]
            , ProductSpec [RepetitionSingle EmptyElement]
            ]
    addRule name rule
    return [RepetitionSingle (RuleElement' name)]

-- Range: Repeat n (Just m) -> n required + (0 to m) optional
-- At least n, at most n+m
normalizeRepetition (RepetitionRep (Repeat n (Just m)) elem) = do
    normalizedElem <- normalizeElement elem
    name <- freshName
    -- Create alternations: empty | elem | elem^2 | ... | elem^m
    let alternatives = map (\k -> if k == 0
                                   then ProductSpec [RepetitionSingle EmptyElement]
                                   else ProductSpec $ replicate k (RepetitionSingle normalizedElem))
                           [0..fromIntegral m]
    let rule = Rule name Equals $ SumSpec alternatives
    addRule name rule
    -- Return n required copies followed by the optional part
    let required = replicate (fromIntegral n) (RepetitionSingle normalizedElem)
        optional = RepetitionSingle (RuleElement' name)
    return $ required ++ [optional]

-- Zero or more: Repeat 0 Nothing -> elem*
normalizeRepetition (RepetitionRep (Repeat 0 Nothing) elem) = do
    normalizedElem <- normalizeElement elem
    name <- freshName
    -- Create recursive rule: empty | elem name
    let rule = Rule name Equals $ SumSpec
            [ ProductSpec [RepetitionSingle EmptyElement]
            , ProductSpec [ RepetitionSingle normalizedElem
                          , RepetitionSingle (RuleElement' name)
                          ]
            ]
    addRule name rule
    return [RepetitionSingle (RuleElement' name)]

-- At least N: Repeat n Nothing -> elem^n elem*
normalizeRepetition (RepetitionRep (Repeat n Nothing) elem) = do
    normalizedElem <- normalizeElement elem
    name <- freshName
    -- Create recursive rule: empty | elem name
    let rule = Rule name Equals $ SumSpec
            [ ProductSpec [RepetitionSingle EmptyElement]
            , ProductSpec [ RepetitionSingle normalizedElem
                          , RepetitionSingle (RuleElement' name)
                          ]
            ]
    addRule name rule
    -- Return n required copies followed by the recursive part
    let required = replicate (fromIntegral n) (RepetitionSingle normalizedElem)
        recursive = RepetitionSingle (RuleElement' name)
    return $ required ++ [recursive]

normalizeElement :: Element ('Parsed 'Dedup) -> State NormalizeState (Element ('CFG 'RepetitionElimination))
normalizeElement (RuleElement' name) = return $ RuleElement' name
normalizeElement (LiteralElement lit) = return $ LiteralElement lit
normalizeElement (GroupElement grp) = GroupElement <$> normalizeGroup grp

normalizeGroup :: Group ('Parsed 'Dedup) -> State NormalizeState (Group ('CFG 'RepetitionElimination))
normalizeGroup (Group spec) = Group <$> normalizeSumSpec spec

-- | State for tracking fresh names during group elimination
data GroupEliminationState = GroupEliminationState
    { currentGroupRule :: Text.Text
    , groupCounters :: Map.Map Text.Text Natural  -- Per-rule counters
    , newGroupRules :: RuleMap ('CFG 'GroupElimination)
    }

-- | Generate a fresh group name and increment the counter
freshGroupName :: State GroupEliminationState Text.Text
freshGroupName = do
    st <- get
    let rule = currentGroupRule st
    let n = Map.findWithDefault 0 rule (groupCounters st)
    put $ st { groupCounters = Map.insert rule (n + 1) (groupCounters st) }
    return $ "_" <> rule <> "_grp" <> Text.pack (show n)

-- | Add a new group rule to the state
addGroupRule :: Text.Text -> Rule ('CFG 'GroupElimination) -> State GroupEliminationState ()
addGroupRule name rule = do
    st <- get
    put $ st { newGroupRules = Map.insert name rule (newGroupRules st) }

-- | Find an existing rule with the given spec, if one exists
findExistingGroup :: SumSpec ('CFG 'GroupElimination) -> State GroupEliminationState (Maybe Text.Text)
findExistingGroup spec = do
    gets (Map.foldlWithKey' (\acc name (Rule _ _ ruleSpec) ->
        if ruleSpec == spec then Just name else acc) Nothing . newGroupRules)

-- | Eliminate all groups by converting them to fresh non-terminals
eliminateGroups :: RuleMap ('CFG 'RepetitionElimination) -> RuleMap ('CFG 'GroupElimination)
eliminateGroups inputRules =
    let initialState = GroupEliminationState { currentGroupRule = "", groupCounters = Map.empty, newGroupRules = Map.empty }
        (eliminatedRules, finalState) = runState (traverse eliminateGroupsRule inputRules) initialState
    in Map.union eliminatedRules (newGroupRules finalState)

eliminateGroupsRule :: Rule ('CFG 'RepetitionElimination) -> State GroupEliminationState (Rule ('CFG 'GroupElimination))
eliminateGroupsRule (Rule ident def spec) = do
    modify $ \st -> st { currentGroupRule = ident }  -- Set context for generated names
    eliminatedSpec <- eliminateGroupsSumSpec spec
    return $ Rule ident def eliminatedSpec

eliminateGroupsSumSpec :: SumSpec ('CFG 'RepetitionElimination) -> State GroupEliminationState (SumSpec ('CFG 'GroupElimination))
eliminateGroupsSumSpec (SumSpec prods) = do
    eliminatedProds <- mapM eliminateGroupsProductSpec prods
    return $ SumSpec eliminatedProds

eliminateGroupsProductSpec :: ProductSpec ('CFG 'RepetitionElimination) -> State GroupEliminationState (ProductSpec ('CFG 'GroupElimination))
eliminateGroupsProductSpec (ProductSpec reps) = do
    eliminatedReps <- mapM eliminateGroupsRepetition reps
    return $ ProductSpec eliminatedReps

-- RepetitionRep cannot appear here due to SupportsRepetitions constraint
eliminateGroupsRepetition :: Repetition ('CFG 'RepetitionElimination) -> State GroupEliminationState (Repetition ('CFG 'GroupElimination))
eliminateGroupsRepetition (RepetitionSingle elem) = do
    eliminatedElem <- eliminateGroupsElement elem
    return $ RepetitionSingle eliminatedElem

eliminateGroupsElement :: Element ('CFG 'RepetitionElimination) -> State GroupEliminationState (Element ('CFG 'GroupElimination))
eliminateGroupsElement (RuleElement' name) = return $ RuleElement' name
eliminateGroupsElement (LiteralElement lit) = return $ LiteralElement lit
eliminateGroupsElement EmptyElement = return EmptyElement
eliminateGroupsElement (GroupElement (Group spec)) = do
    eliminatedSpec <- eliminateGroupsSumSpec spec
    existing <- findExistingGroup eliminatedSpec
    case existing of
        Just name -> return $ RuleElement' name
        Nothing -> do
            name <- freshGroupName
            let rule = Rule name Equals eliminatedSpec
            addGroupRule name rule
            return $ RuleElement' name

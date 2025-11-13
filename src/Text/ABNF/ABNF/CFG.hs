{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Text.ABNF.ABNF.CFG where

import Control.Monad.State
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Numeric.Natural (Natural)
import Text.ABNF.ABNF.Types

type RuleMap stage = Map.Map Text.Text (Rule stage)

-- | State for tracking fresh names and new rules during normalization
data NormalizeState = NormalizeState
    { nextFresh :: Natural
    , newRules :: RuleMap ('CFG 'RepetitionElimination)
    }

-- | Generate a fresh rule name and increment the counter
freshName :: State NormalizeState Text.Text
freshName = do
    st <- get
    let n = nextFresh st
    put $ st { nextFresh = n + 1 }
    return $ Text.pack ("_rep" ++ show n)

-- | Add a new rule to the state
addRule :: Text.Text -> Rule ('CFG 'RepetitionElimination) -> State NormalizeState ()
addRule name rule = do
    st <- get
    put $ st { newRules = Map.insert name rule (newRules st) }

-- | Normalize rules by eliminating all repetitions
-- All RepetitionRep instances are converted to RepetitionSingle with generated rules
normalizeRules :: RuleMap ('Parsed 'Dedup) -> RuleMap ('CFG 'RepetitionElimination)
normalizeRules inputRules =
    let initialState = NormalizeState { nextFresh = 0, newRules = Map.empty }
        (normalizedRules, finalState) = runState (traverse normalizeRule inputRules) initialState
    in Map.union normalizedRules (newRules finalState)

normalizeRule :: Rule ('Parsed 'Dedup) -> State NormalizeState (Rule ('CFG 'RepetitionElimination))
normalizeRule (Rule ident def spec) = do
    normalizedSpec <- normalizeSumSpec spec
    return $ Rule ident def normalizedSpec

normalizeSumSpec :: SumSpec ('Parsed 'Dedup) -> State NormalizeState (SumSpec ('CFG 'RepetitionElimination))
normalizeSumSpec (SumSpec prods) = do
    normalizedProds <- mapM normalizeProductSpec prods
    return $ SumSpec normalizedProds

normalizeProductSpec :: ProductSpec ('Parsed 'Dedup) -> State NormalizeState (ProductSpec ('CFG 'RepetitionElimination))
normalizeProductSpec (ProductSpec reps) = do
    normalizedReps <- concat <$> mapM normalizeRepetition reps
    return $ ProductSpec normalizedReps

normalizeRepetition :: Repetition ('Parsed 'Dedup) -> State NormalizeState [Repetition ('CFG 'RepetitionElimination)]
normalizeRepetition (RepetitionSingle elem) = do
    normalizedElem <- normalizeElement elem
    return [RepetitionSingle normalizedElem]

-- Exactly N times: Repeat n (Just 0) -> n copies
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
    let alternatives = map (\k -> ProductSpec $ replicate k (RepetitionSingle normalizedElem))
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

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

import Test.QuickCheck
import Text.ABNF.ABNF.Canonicalizer (dedupNonterminals)
import Text.ABNF.ABNF.Parser (parseABNF)
import Text.ABNF.ABNF.Types
import Text.ABNF.ABNF.CFG (normalizeRules, eliminateGroups)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LText
import Data.List (partition)
import Text.Pretty.Simple (pShow)

instance Arbitrary (Rule ('Parsed 'Raw)) where
    arbitrary = Rule <$> arbitraryRuleName <*> arbitrary <*> arbitrary

instance Arbitrary DefinedAs where
    arbitrary = elements [Equals, Adds]

instance Arbitrary (SumSpec ('Parsed 'Raw)) where
    arbitrary = SumSpec <$> listOf1 arbitrary

instance Arbitrary (ProductSpec ('Parsed 'Raw)) where
    arbitrary = ProductSpec <$> listOf1 arbitrary

instance Arbitrary (Repetition ('Parsed 'Raw)) where
    arbitrary = oneof
        [ RepetitionRep <$> arbitrary <*> arbitrary
        , RepetitionSingle <$> arbitrary
        ]

instance Arbitrary Repeat where
    arbitrary = do
        lower <- fromIntegral <$> (choose (0, 5) :: Gen Int)
        upperOffset <- frequency
            [ (1, return Nothing)  -- Unbounded
            , (3, Just . fromIntegral <$> (choose (0, 10) :: Gen Int))  -- Upper offset (0-10 above lower)
            ]
        return $ Repeat lower upperOffset

instance Arbitrary (Element ('Parsed 'Raw)) where
    arbitrary = sized $ \size ->
        if size <= 0
        then frequency
            [ (5, RuleElement' <$> arbitraryRuleName)
            , (3, LiteralElement <$> arbitrary)
            ]
        else frequency
            [ (5, RuleElement' <$> arbitraryRuleName)
            -- NO RuleElement - that's only for Canonical stage!
            , (2, GroupElement <$> resize (size `div` 2) arbitrary)
            , (3, LiteralElement <$> arbitrary)
            ]

instance Arbitrary (Group ('Parsed 'Raw)) where
    arbitrary = Group <$> arbitrary

instance Arbitrary Literal where
    arbitrary = oneof
        [ CharLit <$> arbitraryText
        , NumLit <$> arbitrary
        ]

instance Arbitrary NumLit where
    arbitrary = oneof
        [ IntLit <$> listOf1 (choose (0, 127))
        , RangeLit <$> choose (0, 64) <*> choose (65, 127)
        ]

-- Helper for generating rule names
arbitraryRuleName :: Gen Text.Text
arbitraryRuleName = Text.pack <$> listOf1 (elements ['a'..'z'])

-- Helper for generating text literals
arbitraryText :: Gen Text.Text
arbitraryText = Text.pack <$> listOf1 (elements (['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9']))

-- Newtype wrapper to suppress default Show output
newtype Rules = Rules [Rule ('Parsed 'Raw)]

instance Arbitrary Rules where
    arbitrary = Rules <$> arbitrary

instance Show Rules where
    show _ = "<rules>"

-- Helper to create property with pretty-printed counterexample
prettyProp :: (Rules -> Bool) -> Property
prettyProp f = property $ \(Rules rules) ->
    counterexample ("\n" ++ LText.unpack (pShow rules)) $ f (Rules rules)

prop_dedup_no_adds :: Property
prop_dedup_no_adds = prettyProp $ \(Rules rules) ->
    case dedupNonterminals rules of
        Nothing -> True  -- Malformed ABNF (hanging adds), so property holds vacuously
        Just ruleMap -> all hasEquals (Map.elems ruleMap)
    where
        hasEquals (Rule _ Equals _) = True
        hasEquals (Rule _ Adds _) = False

prop_hanging_adds_detection :: Property
prop_hanging_adds_detection = prettyProp $ \(Rules rules) ->
    let hasHangingAdds = checkHangingAdds rules
        result = dedupNonterminals rules
    in case (hasHangingAdds, result) of
        (True, Nothing) -> True
        (False, Just _) -> True
        _ -> False
    where
        checkHangingAdds rs =
            let (defs, adds) = partition isEquals rs
                defNames = map (\(Rule name _ _) -> name) defs
                addNames = map (\(Rule name _ _) -> name) adds
            in not (all (`elem` defNames) addNames)

        isEquals (Rule _ Equals _) = True
        isEquals (Rule _ Adds _) = False

-- Generator for valid ABNF text with optional elements
arbitraryABNF :: Gen Text.Text
arbitraryABNF = do
    numRules <- choose (1, 5)
    rules <- vectorOf numRules arbitraryABNFRule
    return $ Text.unlines rules

arbitraryABNFRule :: Gen Text.Text
arbitraryABNFRule = do
    name <- arbitraryRuleName
    body <- arbitraryABNFBody
    return $ name <> Text.pack " = " <> body

arbitraryABNFBody :: Gen Text.Text
arbitraryABNFBody = oneof
    [ arbitraryRuleName  -- Simple rule reference
    , do  -- Rule with optional element
        before <- arbitraryRuleName
        opt <- arbitraryRuleName
        after <- arbitraryRuleName
        return $ before <> Text.pack " [" <> opt <> Text.pack "] " <> after
    , do  -- Literal
        lit <- arbitraryText
        return $ Text.pack "\"" <> lit <> Text.pack "\""
    ]

-- | Property: After normalization and group elimination,
-- no ProductSpec should have an empty list of repetitions
prop_no_empty_productspecs :: Property
prop_no_empty_productspecs = prettyProp $ \(Rules rules) ->
    let inputSize = length rules
        result = case dedupNonterminals rules of
            Nothing -> True  -- Malformed ABNF, property holds vacuously
            Just ruleMap ->
                let normalized = normalizeRules ruleMap
                    eliminated = eliminateGroups normalized
                    passing = all checkRule (Map.elems eliminated)
                in passing
    in result
    where
        checkRule :: Rule ('CFG 'GroupElimination) -> Bool
        checkRule (Rule name _ sumSpec) = checkSumSpec sumSpec

        checkSumSpec :: SumSpec ('CFG 'GroupElimination) -> Bool
        checkSumSpec (SumSpec prods) = all checkProductSpec prods

        checkProductSpec :: ProductSpec ('CFG 'GroupElimination) -> Bool
        checkProductSpec (ProductSpec []) = False  -- Empty ProductSpec is invalid!
        checkProductSpec (ProductSpec reps) = all checkRepetition reps

        checkRepetition :: Repetition ('CFG 'GroupElimination) -> Bool
        checkRepetition (RepetitionSingle elem) = checkElement elem

        checkElement :: Element ('CFG 'GroupElimination) -> Bool
        checkElement (RuleElement' _) = True
        checkElement (LiteralElement _) = True
        checkElement EmptyElement = True

main :: IO ()
main = do
    putStrLn "Testing prop_dedup_no_adds:"
    quickCheck prop_dedup_no_adds
    putStrLn "\nTesting prop_hanging_adds_detection:"
    quickCheck prop_hanging_adds_detection
    putStrLn "\nTesting prop_no_empty_productspecs:"
    quickCheck prop_no_empty_productspecs

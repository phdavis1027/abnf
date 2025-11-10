{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DataKinds #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

import Test.QuickCheck
import Text.ABNF.ABNF.Canonicalizer (dedupNonterminals)
import Text.ABNF.ABNF.Parser (parseABNF)
import Text.ABNF.ABNF.Types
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
    arbitrary = Repetition <$> arbitrary <*> arbitrary

instance Arbitrary Repeat where
    arbitrary = do
        lower <- choose (0, 5)
        upper <- frequency
            [ (1, return Nothing)  -- Unbounded
            , (3, Just <$> choose (lower, lower + 10))  -- Upper bound >= lower bound
            ]
        return $ Repeat lower upper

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
            , (2, OptionElement <$> resize (size `div` 2) arbitrary)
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

prop_options_in_unit_repetitions :: Property
prop_options_in_unit_repetitions = forAll arbitraryABNF $ \abnfText ->
    case parseABNF "test" abnfText of
        Left _ -> property True  -- Parse error, property holds vacuously
        Right rules -> counterexample (Text.unpack abnfText) $ all checkRule rules
    where
        checkRule :: Rule ('Parsed 'Raw) -> Bool
        checkRule (Rule _ _ spec) = checkSumSpec spec

        checkSumSpec :: SumSpec ('Parsed 'Raw) -> Bool
        checkSumSpec (SumSpec prods) = all checkProductSpec prods

        checkProductSpec :: ProductSpec ('Parsed 'Raw) -> Bool
        checkProductSpec (ProductSpec reps) = all checkRepetition reps

        checkRepetition :: Repetition ('Parsed 'Raw) -> Bool
        checkRepetition (Repetition rep elem) =
            case elem of
                OptionElement _ -> rep == Repeat 1 (Just 1)
                GroupElement grp -> checkGroup grp
                _ -> True

        checkGroup :: Group ('Parsed 'Raw) -> Bool
        checkGroup (Group spec) = checkSumSpec spec

main :: IO ()
main = do
    putStrLn "Testing prop_dedup_no_adds:"
    quickCheck prop_dedup_no_adds
    putStrLn "\nTesting prop_hanging_adds_detection:"
    quickCheck prop_hanging_adds_detection
    putStrLn "\nTesting prop_options_in_unit_repetitions:"
    quickCheck prop_options_in_unit_repetitions

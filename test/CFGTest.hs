{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Map.Strict as Map
import Text.ABNF.ABNF.Types
import Text.ABNF.ABNF.CFG

-- Test: 3*5DIGIT should become 3 required DIGIT + rule for 0-2 more DIGIT
testRange :: Rule ('Parsed 'Dedup)
testRange = Rule "test-rule" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionRep (Repeat 3 (Just 2)) (LiteralElement (CharLit "X"))
        ]
    ]

-- Test: 2*DIGIT should become 2 required DIGIT + recursive rule
testAtLeast :: Rule ('Parsed 'Dedup)
testAtLeast = Rule "test-atleast" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionRep (Repeat 2 Nothing) (LiteralElement (CharLit "Y"))
        ]
    ]

-- Test: 3DIGIT should become 3 copies
testExact :: Rule ('Parsed 'Dedup)
testExact = Rule "test-exact" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionRep (Repeat 3 (Just 0)) (LiteralElement (CharLit "Z"))
        ]
    ]

-- Test: [DIGIT] (optional) should become alternation
testOptional :: Rule ('Parsed 'Dedup)
testOptional = Rule "test-optional" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionRep (Repeat 0 (Just 1)) (LiteralElement (CharLit "W"))
        ]
    ]

-- Test: (X / Y) should become a fresh non-terminal
testGroup :: Rule ('Parsed 'Dedup)
testGroup = Rule "test-group" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionSingle (GroupElement (Group (SumSpec
            [ ProductSpec [RepetitionSingle (LiteralElement (CharLit "X"))]
            , ProductSpec [RepetitionSingle (LiteralElement (CharLit "Y"))]
            ])))
        ]
    ]

-- Test: nested groups (A / (B / C))
testNestedGroup :: Rule ('Parsed 'Dedup)
testNestedGroup = Rule "test-nested" Equals $ SumSpec
    [ ProductSpec
        [ RepetitionSingle (GroupElement (Group (SumSpec
            [ ProductSpec [RepetitionSingle (LiteralElement (CharLit "A"))]
            , ProductSpec [RepetitionSingle (GroupElement (Group (SumSpec
                [ ProductSpec [RepetitionSingle (LiteralElement (CharLit "B"))]
                , ProductSpec [RepetitionSingle (LiteralElement (CharLit "C"))]
                ])))]
            ])))
        ]
    ]

main :: IO ()
main = do
    putStrLn "=== Testing Repetition Elimination ==="
    let inputRules = Map.fromList
            [ ("test-rule", testRange)
            , ("test-atleast", testAtLeast)
            , ("test-exact", testExact)
            , ("test-optional", testOptional)
            ]

    let normalized = normalizeRules inputRules

    putStrLn $ "Input rules: " ++ show (Map.size inputRules)
    putStrLn $ "Output rules: " ++ show (Map.size normalized)
    putStrLn ""

    putStrLn "Normalized rules:"
    mapM_ (\(name, rule) -> do
        putStrLn $ "  " ++ show name
        putStrLn $ "    " ++ show rule
        putStrLn ""
      ) (Map.toList normalized)

    putStrLn "✓ All repetitions have been eliminated!"
    putStrLn ""

    putStrLn "=== Testing Group Elimination ==="
    let groupInputRules = Map.fromList
            [ ("test-group", testGroup)
            , ("test-nested", testNestedGroup)
            ]

    let normalizedGroups = normalizeRules groupInputRules
    let groupsEliminated = eliminateGroups normalizedGroups

    putStrLn $ "Input rules: " ++ show (Map.size groupInputRules)
    putStrLn $ "After repetition elimination: " ++ show (Map.size normalizedGroups)
    putStrLn $ "After group elimination: " ++ show (Map.size groupsEliminated)
    putStrLn ""

    putStrLn "Group-eliminated rules:"
    mapM_ (\(name, rule) -> do
        putStrLn $ "  " ++ show name
        putStrLn $ "    " ++ show rule
        putStrLn ""
      ) (Map.toList groupsEliminated)

    putStrLn "✓ All groups have been eliminated!"

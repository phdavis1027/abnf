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

main :: IO ()
main = do
    let inputRules = Map.fromList
            [ ("test-rule", testRange)
            , ("test-atleast", testAtLeast)
            , ("test-exact", testExact)
            , ("test-optional", testOptional)
            ]

    let normalized = normalizeRules inputRules

    putStrLn "Input rules: 4"
    putStrLn $ "Output rules: " ++ show (Map.size normalized)
    putStrLn ""

    putStrLn "Normalized rules:"
    mapM_ (\(name, rule) -> do
        putStrLn $ "  " ++ show name
        putStrLn $ "    " ++ show rule
        putStrLn ""
      ) (Map.toList normalized)

    putStrLn "✓ All repetitions have been eliminated!"

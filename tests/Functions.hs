{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Functions where

import qualified DataFrame as D
import DataFrame.Functions (sanitize)
import qualified DataFrame.Functions as F
import qualified DataFrame.Internal.Column as DI
import Test.Tasty
import Test.Tasty.HUnit

-- TestTree cases for the sanitize function
sanitizeIdentifiers :: TestTree
sanitizeIdentifiers =
    testGroup
        "sanitizeIdentifiers"
        [ testCase "Reserved word 'Data' should become '_data_'" $
            assertEqual
                "Reserved word 'Data' should become '_data_'"
                "_data_"
                (sanitize "Data")
        , testCase "Spaces should become underscores" $
            assertEqual
                "Spaces should become underscores"
                "my_data"
                (sanitize "My Data")
        , testCase "Punctuation and parentheses should be handled" $
            assertEqual
                "Punctuation and parentheses should be handled"
                "distance_km_h"
                (sanitize "Distance (km/h)")
        , testCase "Leading digit should be wrapped" $
            assertEqual
                "Leading digit should be wrapped"
                "_0_age_"
                (sanitize "0 Age")
        , testCase "Valid camelCase should be unchanged" $
            assertEqual
                "Valid camelCase should be unchanged"
                "camelCaseStr"
                (sanitize "camelCaseStr")
        , testCase "Valid camelCase with invalid characters mixed in" $
            assertEqual
                "Valid camelCase with invalid characters mixed in"
                "camelcase_str"
                (sanitize "camelCase$Str")
        , testCase "Valid snake_case should remain unchanged" $
            assertEqual
                "Valid snake_case should remain unchanged"
                "snake_case_str"
                (sanitize "snake_case_str")
        , testCase "Leading digit with snake_case should be wrapped" $
            assertEqual
                "Leading digit with snake_case should be wrapped"
                "_12_snake_case_"
                (sanitize "12_snake_case")
        , testCase "All symbols should become underscores" $
            assertEqual
                "All symbols should become underscores"
                "_____"
                (sanitize "***")
        ]
df :: D.DataFrame
df =
    D.fromNamedColumns
        [("A", DI.fromList [(1 :: Int) .. 10])]

testSum :: TestTree
testSum =
    testCase
        "testSum"
        ( assertEqual
            "Sum first 10 numbers"
            ( D.fromNamedColumns
                [ ("A", DI.fromList [(1 :: Int) .. 10])
                , ("sum", DI.fromList (replicate 10 (55 :: Int)))
                ]
            )
            (D.derive "sum" (F.sum (F.col @Int "A")) df)
        )

tests :: TestTree
tests =
    testGroup
        "DataFrame.Functions tests"
        [ sanitizeIdentifiers
        , testSum
        ]

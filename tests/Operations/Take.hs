{-# LANGUAGE OverloadedStrings #-}

module Operations.Take where

import qualified DataFrame as D
import qualified DataFrame.Internal.Column as DI
import qualified DataFrame.Internal.DataFrame as D

import Test.Tasty
import Test.Tasty.HUnit

testData :: D.DataFrame
testData =
    D.fromNamedColumns
        [ ("test1", DI.fromList ([1 .. 26] :: [Int]))
        , ("test2", DI.fromList ['a' .. 'z'])
        ]

takeWAI :: TestTree
takeWAI =
    testCase
        "takeWAI"
        ( assertEqual
            "Gets first 10 numbers"
            (Just $ D.fromList [(1 :: Int) .. 10])
            (D.getColumn "test1" $ D.take 10 testData)
        )

takeLastWAI :: TestTree
takeLastWAI =
    testCase
        "takeLastWAI"
        ( assertEqual
            "Gets first 10 numbers"
            (Just $ D.fromList [(17 :: Int) .. 26])
            (D.getColumn "test1" $ D.takeLast 10 testData)
        )

lengthEqualsTakeParam :: TestTree
lengthEqualsTakeParam =
    testCase
        "lengthEqualsTakeParam"
        (assertEqual "should be (5, 2)" (5, 2) (D.dimensions $ D.take 5 testData))

lengthGreaterThanTakeParam :: TestTree
lengthGreaterThanTakeParam =
    testCase
        "lengthGreaterThanTakeParam"
        (assertEqual "should be (26, 2)" (26, 2) (D.dimensions $ D.take 30 testData))

emptyIsZero :: TestTree
emptyIsZero =
    testCase
        "emptyIsZero"
        (assertEqual "should be (0, 0)" (0, 0) (D.dimensions $ D.take 5 D.empty))

negativeIsZero :: TestTree
negativeIsZero =
    testCase
        "negativeIsZero"
        (assertEqual "should be (0, 2)" (0, 2) (D.dimensions $ D.take (-1) testData))

lengthEqualsTakeLastParam :: TestTree
lengthEqualsTakeLastParam =
    testCase
        "lengthEqualsTakeLastParam"
        (assertEqual "should be (5, 2)" (5, 2) (D.dimensions $ D.takeLast 5 testData))

lengthGreaterThanTakeLastParam :: TestTree
lengthGreaterThanTakeLastParam =
    testCase
        "lengthGreaterThanTakeLastParam"
        (assertEqual "should be (26, 2)" (26, 2) (D.dimensions $ D.takeLast 30 testData))

emptyIsZeroTakeLast :: TestTree
emptyIsZeroTakeLast =
    testCase
        "emptyIsZeroTakeLast"
        (assertEqual "should be (0, 0)" (0, 0) (D.dimensions $ D.takeLast 5 D.empty))

negativeIsZeroTakeLast :: TestTree
negativeIsZeroTakeLast =
    testCase
        "negativeIsZeroTakeLast"
        (assertEqual "should be (0, 2)" (0, 2) (D.dimensions $ D.takeLast (-1) testData))

tests :: TestTree
tests =
    testGroup
        "DataFrame.Operations.Take tests"
        [ takeWAI
        , takeLastWAI
        , lengthEqualsTakeParam
        , lengthGreaterThanTakeParam
        , emptyIsZero
        , negativeIsZero
        , lengthEqualsTakeLastParam
        , lengthGreaterThanTakeLastParam
        , emptyIsZeroTakeLast
        , negativeIsZeroTakeLast
        ]

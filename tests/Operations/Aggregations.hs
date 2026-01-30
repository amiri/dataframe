{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Operations.Aggregations where

import qualified Data.Text as T
import qualified DataFrame as D
import qualified DataFrame.Functions as F
import qualified DataFrame.Internal.Column as DI

import Data.Function
import Test.Tasty
import Test.Tasty.HUnit

values :: [(T.Text, DI.Column)]
values =
    [ ("test1", DI.fromList ([1, 1, 1, 2, 2, 2, 3, 3, 3, 1, 1, 1] :: [Int]))
    , ("test2", DI.fromList ([12, 11 .. 1] :: [Int]))
    , ("test3", DI.fromList ([1 .. 12] :: [Int]))
    , ("test4", DI.fromList ['a' .. 'l'])
    , ("test4", DI.fromList (map show ['a' .. 'l']))
    , ("test6", DI.fromList ([1 .. 12] :: [Integer]))
    ]

testData :: D.DataFrame
testData = D.fromNamedColumns values

foldAggregation :: TestTree
foldAggregation =
    testCase
        "foldAggregation"
        ( assertEqual
            "Counting elements after grouping gives correct numbers"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [6 :: Int, 3, 3])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate [F.count (F.col @Int "test2") `F.as` "test2"]
                & D.sortBy [D.Asc "test1"]
            )
        )

numericAggregation :: TestTree
numericAggregation =
    testCase
        "numericAggregation"
        ( assertEqual
            "Mean works for ints"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [6.5 :: Double, 8.0, 5.0])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate [F.mean (F.col @Int "test2") `F.as` "test2"]
                & D.sortBy [D.Asc "test1"]
            )
        )

numericAggregationOfUnaggregatedUnaryOp :: TestTree
numericAggregationOfUnaggregatedUnaryOp =
    testCase
        "numericAggregationOfUnaggregatedUnaryOp"
        ( assertEqual
            "Mean works for ints"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [6.5 :: Double, 8.0, 5.0])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate
                    [ F.mean (F.lift (fromIntegral @Int @Double) (F.col @Int "test2")) `F.as` "test2"
                    ]
                & D.sortBy [D.Asc "test1"]
            )
        )

numericAggregationOfUnaggregatedBinaryOp :: TestTree
numericAggregationOfUnaggregatedBinaryOp =
    testCase
        "numericAggregationOfUnaggregatedBinaryOp"
        ( assertEqual
            "Mean works for ints"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [13 :: Double, 16, 10])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate [F.mean (F.col @Int "test2" + F.col @Int "test2") `F.as` "test2"]
                & D.sortBy [D.Asc "test1"]
            )
        )

reduceAggregationOfUnaggregatedUnaryOp :: TestTree
reduceAggregationOfUnaggregatedUnaryOp =
    testCase
        "reduceAggregationOfUnaggregatedUnaryOp"
        ( assertEqual
            "Mean works for ints"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [12 :: Double, 9, 6])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate
                    [ F.maximum (F.lift (fromIntegral @Int @Double) (F.col @Int "test2"))
                        `F.as` "test2"
                    ]
                & D.sortBy [D.Asc "test1"]
            )
        )

reduceAggregationOfUnaggregatedBinaryOp :: TestTree
reduceAggregationOfUnaggregatedBinaryOp =
    testCase
        "reduceAggregationOfUnaggregatedBinaryOp"
        ( assertEqual
            "Mean works for ints"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [1 :: Int, 2, 3])
                , ("test2", DI.fromList [24 :: Int, 18, 12])
                ]
            )
            ( testData
                & D.groupBy ["test1"]
                & D.aggregate
                    [F.maximum (F.col @Int "test2" + F.col @Int "test2") `F.as` "test2"]
                & D.sortBy [D.Asc "test1"]
            )
        )

tests :: TestTree
tests =
    testGroup
        "DataFrame.Operations.Aggregrations tests"
        [ foldAggregation
        , numericAggregation
        , numericAggregationOfUnaggregatedUnaryOp
        , numericAggregationOfUnaggregatedBinaryOp
        , reduceAggregationOfUnaggregatedUnaryOp
        , reduceAggregationOfUnaggregatedBinaryOp
        ]

{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Operations.Statistics where

import qualified Data.Vector.Unboxed as VU
import qualified DataFrame as D
import qualified DataFrame.Internal.Statistics as D

import Assertions
import Test.Tasty
import Test.Tasty.HUnit

medianOfOddLengthDataSet :: TestTree
medianOfOddLengthDataSet =
    testCase
        "medianOfOddLengthDataSet"
        ( assertEqual
            "Median of an odd length data set"
            (D.median' (VU.fromList @Double [179.94, 231.94, 839.06, 534.23, 248.94]))
            248.94
        )

medianOfEvenLengthDataSet :: TestTree
medianOfEvenLengthDataSet =
    testCase
        "medianOfEvenLengthDataSet"
        ( assertEqual
            "Median of an even length data set"
            (D.median' (VU.fromList @Double [179.94, 231.94, 839.06, 534.23, 248.94, 276.37]))
            262.655
        )

medianOfEmptyDataSet :: TestTree
medianOfEmptyDataSet =
    testCase
        "medianOfEmptyDataSet"
        ( assertExpectException
            "[Error Case]"
            (D.emptyDataSetError "median")
            (print $ D.median' (VU.fromList @Double []))
        )

skewnessOfDataSetWithSameElements :: TestTree
skewnessOfDataSetWithSameElements =
    testCase
        "skewnessOfDataSetWithSameElements"
        ( assertBool
            "Skewness of a data set with the same elements"
            (isNaN (D.skewness' @Double (VU.fromList $ replicate 10 42.0)))
        )

skewnessOfSymmetricDataSet :: TestTree
skewnessOfSymmetricDataSet =
    testCase
        "skewnessOfSymmetricDataSet"
        ( assertEqual
            "Skewness of a symmetric data set"
            (D.skewness' (VU.fromList [-3.0 :: Double, -2.0, -1.5, 0, 1.5, 2.0, 3.0]))
            0
        )

skewnessOfSimpleDataSet :: TestTree
skewnessOfSimpleDataSet =
    testCase
        "skewnessOfSimpleDataSet"
        ( assertBool
            "Skewness of a simple data set"
            ( abs
                ( D.skewness' (VU.fromList [25 :: Int, 28, 26, 30, 40, 50, 40])
                    - 0.566_731_633_676
                )
                < 1e-12
            )
        )

skewnessOfEmptyDataSet :: TestTree
skewnessOfEmptyDataSet =
    testCase
        "skewnessOfEmptyDataSet"
        ( assertEqual
            "Skewness of an empty data set"
            (D.skewness' @Double (VU.fromList []))
            0
        )

twoQuantileOfOddLengthDataSet :: TestTree
twoQuantileOfOddLengthDataSet =
    testCase
        "twoQuantileOfOddLengthDataSet"
        ( assertEqual
            "2-quantile of an odd length data set"
            ( D.quantiles'
                (VU.fromList [0, 1, 2])
                2
                (VU.fromList [179.94 :: Double, 231.94, 839.06, 534.23, 248.94])
            )
            (VU.fromList [179.94, 248.94, 839.06])
        )

twoQuantileOfEvenLengthDataSet :: TestTree
twoQuantileOfEvenLengthDataSet =
    testCase
        "twoQuantileOfEvenLengthDataSet"
        ( assertEqual
            "2-quantile of an even length data set"
            ( D.quantiles'
                (VU.fromList [0, 1, 2])
                2
                (VU.fromList [179.94 :: Double, 231.94, 839.06, 534.23, 248.94, 276.37])
            )
            (VU.fromList [179.94, 262.655, 839.06])
        )

quartilesOfOddLengthDataSet :: TestTree
quartilesOfOddLengthDataSet =
    testCase
        "quartilesOfOddLengthDataSet"
        ( assertEqual
            "Quartiles of an odd length data set"
            ( D.quantiles'
                (VU.fromList [0, 1, 2, 3, 4])
                4
                (VU.fromList [3 :: Int, 6, 7, 8, 8, 9, 10, 13, 15, 16, 20])
            )
            (VU.fromList [3, 7.5, 9, 14, 20])
        )

quartilesOfEvenLengthDataSet :: TestTree
quartilesOfEvenLengthDataSet =
    testCase
        "quartilesOfEvenLengthDataSet"
        ( assertEqual
            "Quartiles of an even length data set"
            ( D.quantiles'
                (VU.fromList [0, 1, 2, 3, 4])
                4
                (VU.fromList [3 :: Int, 6, 7, 8, 8, 10, 13, 15, 16, 20])
            )
            (VU.fromList [3, 7.25, 9, 14.5, 20])
        )

deciles :: TestTree
deciles =
    testCase
        "deciles"
        ( assertEqual
            "Deciles"
            ( D.quantiles'
                (VU.fromList [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10])
                10
                (VU.fromList [4 :: Int, 7, 3, 1, 11, 6, 2, 9, 8, 10, 5])
            )
            (VU.fromList [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11])
        )

interQuartileRangeOfOddLengthDataSet :: TestTree
interQuartileRangeOfOddLengthDataSet =
    testCase
        "interQuartileRangeOfOddLengthDataSet"
        ( assertEqual
            "Inter quartile range of an odd length data set"
            ( D.interQuartileRange'
                (VU.fromList [3 :: Int, 6, 7, 8, 8, 9, 10, 13, 15, 16, 20])
            )
            6.5
        )

interQuartileRangeOfEvenLengthDataSet :: TestTree
interQuartileRangeOfEvenLengthDataSet =
    testCase
        "interQuartileRangeOfEvenLengthDataSet"
        ( assertEqual
            "Inter quartile range of an even length data set"
            (D.interQuartileRange' (VU.fromList [3 :: Int, 6, 7, 8, 8, 10, 13, 15, 16, 20]))
            7.25
        )

wrongQuantileNumber :: TestTree
wrongQuantileNumber =
    testCase
        "wrongQuantileNumber"
        ( assertExpectException
            "[Error Case]"
            (D.wrongQuantileNumberError 1)
            (print $ D.quantiles' (VU.fromList [0]) 1 (VU.fromList [1 :: Int, 2, 3, 4, 5]))
        )

wrongQuantileIndex :: TestTree
wrongQuantileIndex =
    testCase
        "wrongQuantileIndex"
        ( assertExpectException
            "[Error Case]"
            (D.wrongQuantileIndexError (VU.fromList [5]) 4)
            (print $ D.quantiles' (VU.fromList [5]) 4 (VU.fromList [1 :: Int, 2, 3, 4, 5]))
        )

summarizeOptional :: TestTree
summarizeOptional =
    testCase
        "summarizeOptional"
        ( assertEqual
            "Summarizes `Num a => Maybe a` column"
            3 -- The three columns should be Statistics, A, and B
            ( D.nColumns
                ( D.summarize
                    ( D.fromNamedColumns
                        [ ("A", D.fromList [1 :: Int, 2])
                        , ("B", D.fromList [Just (1 :: Int), Nothing])
                        ]
                    )
                )
            )
        )

tests :: TestTree
tests =
    testGroup
        "DataFrame.Operations.Statistics tests"
        [ medianOfOddLengthDataSet
        , medianOfEvenLengthDataSet
        , medianOfEmptyDataSet
        , skewnessOfDataSetWithSameElements
        , skewnessOfSymmetricDataSet
        , skewnessOfSimpleDataSet
        , skewnessOfEmptyDataSet
        , twoQuantileOfOddLengthDataSet
        , twoQuantileOfEvenLengthDataSet
        , quartilesOfOddLengthDataSet
        , quartilesOfEvenLengthDataSet
        , deciles
        , interQuartileRangeOfOddLengthDataSet
        , interQuartileRangeOfEvenLengthDataSet
        , wrongQuantileNumber
        , wrongQuantileIndex
        , summarizeOptional
        ]

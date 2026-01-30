{-# LANGUAGE OverloadedStrings #-}

module Operations.Sort where

import Assertions
import Data.Char
import qualified Data.Text as T
import qualified DataFrame as D
import qualified DataFrame.Internal.Column as DI
import System.Random
import System.Random.Shuffle (shuffle')
import Test.Tasty
import Test.Tasty.HUnit

values :: [(T.Text, DI.Column)]
values =
    let
        ns = shuffle' [(1 :: Int) .. 26] 26 $ mkStdGen 252
     in
        [ ("test1", DI.fromList ns)
        , ("test2", DI.fromList (map (chr . (+ 96)) ns))
        ]

testData :: D.DataFrame
testData = D.fromNamedColumns values

moreTestData :: D.DataFrame
moreTestData =
    D.fromNamedColumns
        [ ("test1", DI.fromList $ replicate 10 (0 :: Int) ++ replicate 10 1)
        , ("test2", DI.fromList $ [1 :: Int .. 10] ++ [1 .. 10])
        ]

sortByAscendingWAI :: TestTree
sortByAscendingWAI =
    testCase
        "sortByAscendingWAI"
        ( assertEqual
            "Sorting rows by ascending works as intended"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList [(1 :: Int) .. 26])
                , ("test2", DI.fromList ['a' .. 'z'])
                ]
            )
            (D.sortBy [D.Asc "test1"] testData)
        )

sortByDescendingWAI :: TestTree
sortByDescendingWAI =
    testCase
        "sortByDescendingWAI"
        ( assertEqual
            "Sorting rows by descending works as intended"
            ( D.fromNamedColumns
                [ ("test1", DI.fromList $ reverse [(1 :: Int) .. 26])
                , ("test2", DI.fromList $ reverse ['a' .. 'z'])
                ]
            )
            (D.sortBy [D.Desc "test1"] testData)
        )

sortByTwoColumns :: TestTree
sortByTwoColumns =
    testCase
        "sortByTwoColumns"
        ( assertEqual
            "Sorting moreTestData (which is already sorted) is idempotent."
            moreTestData
            (D.sortBy [D.Asc "test1", D.Asc "test2"] moreTestData)
        )

sortByOneColumnAscOneColumnDesc :: TestTree
sortByOneColumnAscOneColumnDesc =
    testCase
        "sortByOneColumnAscOneColumnDesc"
        ( assertEqual
            "Sorting moreTestData by Desc of test2 reverses the order of the second column."
            ( D.fromNamedColumns
                [ ("test1", DI.fromList $ replicate 10 (0 :: Int) ++ replicate 10 1)
                , ("test2", DI.fromList $ [10 :: Int, 9 .. 1] ++ [10, 9 .. 1])
                ]
            )
            (D.sortBy [D.Asc "test1", D.Desc "test2"] moreTestData)
        )

sortByColumnDoesNotExist :: TestTree
sortByColumnDoesNotExist =
    testCase
        "sortByColumnDoesNotExist"
        ( assertExpectException
            "[Error Case]"
            (D.columnNotFound "[\"test0\"]" "sortBy" (D.columnNames testData))
            (print $ D.sortBy [D.Asc "test0"] testData)
        )

tests :: TestTree
tests =
    testGroup
        "DataFrame.Operations.Sort tests"
        [ sortByAscendingWAI
        , sortByDescendingWAI
        , sortByColumnDoesNotExist
        , sortByTwoColumns
        , sortByOneColumnAscOneColumnDesc
        ]

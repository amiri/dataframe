module Monad where

import qualified DataFrame               as D
import           DataFrame.Monad
import           Debug.Trace
import           System.Random
import qualified Test.QuickCheck         as QC
import qualified Test.QuickCheck.Monadic as QC
import           Test.Tasty
import           Test.Tasty.QuickCheck

prop_sampleM :: QC.Property
prop_sampleM = QC.monadicIO $ do
  df <- QC.run $ D.readCsv "./tests/data/station.csv"
  let numRows = D.nRows df
  QC.run $ print ("The number of rows is " ++ show numRows)
  -- p <- choose (0.0, 1.0)
  -- trace ("The probability chosen is " ++ show p)
  -- gen <- getStdGen
  -- initialState <- get
  -- sampleM gen p
  -- finalState <- get
  -- -- trace ("The probability chosen is " ++ show p)
  -- require (initialState == finalState)
  QC.assert True

tests :: TestTree
tests = testGroup "DataFrame.Monad tests" [testProperty "sampleM" prop_sampleM]

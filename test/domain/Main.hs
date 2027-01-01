-- | Runs the domain tests.
module Main (main) where

import qualified BoardTest
import Check (runCases)
import qualified ColorTest
import qualified CpuTest
import qualified GameTest
import qualified SearchTest
import qualified SettingTest

-- | Runs the cases of every module.
main :: IO ()
main = runCases (concat
  [ ColorTest.cases
  , SettingTest.cases
  , BoardTest.cases
  , SearchTest.cases
  , CpuTest.cases
  , GameTest.cases
  ])

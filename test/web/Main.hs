-- | Runs the web boundary tests.
module Main (main) where

import qualified WebTest
import Test.Tasty (defaultMain)

-- | Runs every web test.
main :: IO ()
main = defaultMain WebTest.tests

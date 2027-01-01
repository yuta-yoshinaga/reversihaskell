-- | Runs the web boundary tests.
module Main (main) where

import qualified RouterTest
import qualified BrowserTest
import qualified WebTest
import Test.Tasty (defaultMain, testGroup)

-- | Runs every web test.
main :: IO ()
main = defaultMain (testGroup "web" [WebTest.tests, RouterTest.tests, BrowserTest.tests])

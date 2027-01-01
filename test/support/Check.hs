-- | Small dependency-free equality checks for domain tests.
module Check (Case, equal, runCases) where
import Control.Monad (unless)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | A named test case.
type Case = IO Bool
-- | Compares expected and actual values and reports both on failure.
equal :: (Eq a, Show a) => String -> String -> a -> a -> IO Bool
equal group name expected actual = do
  let ok = expected == actual
  unless ok $ hPutStrLn stderr (group ++ "." ++ name ++ "\nexpected: " ++ show expected ++ "\nactual: " ++ show actual)
  pure ok
-- | Runs cases, failing if a case fails or no cases were provided.
runCases :: [Case] -> IO ()
runCases cases = do
  results <- sequence cases
  let total = length results
      passed = length (filter id results)
  putStrLn (show total ++ " cases ran")
  if total == 0 || passed /= total then exitFailure else pure ()

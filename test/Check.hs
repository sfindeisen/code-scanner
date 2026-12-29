-- | A minimal test harness.
module Check (Check, check, equal, group, runChecks) where

import Control.Exception (SomeException, try)
import System.Exit (exitFailure)

-- | A name and what went wrong, if anything did.
data Check = Check String (IO (Maybe String))

check :: String -> IO Bool -> Check
check name holds = Check name ((\ok -> if ok then Nothing else Just "does not hold") <$> holds)

equal :: (Eq a, Show a) => String -> a -> a -> Check
equal name expected actual = Check name $ pure $
    if expected == actual then Nothing
    else Just ("expected " ++ show expected ++ "\n    but got  " ++ show actual)

group :: String -> [Check] -> [Check]
group title checks = [Check (title ++ ": " ++ name) run | Check name run <- checks]

runChecks :: [Check] -> IO ()
runChecks checks = do
    failures <- concat <$> mapM runOne checks
    mapM_ putStrLn failures
    putStrLn (show (length checks) ++ " checks, " ++ show (length failures) ++ " failed")
    if null failures then pure () else exitFailure
  where
    runOne (Check name run) = describe name . either (Just . ofException) id <$> try run
    describe name = maybe [] (\problem -> ["FAILED " ++ take 200 name ++ "\n    " ++ problem])
    ofException e = "threw " ++ show (e :: SomeException)

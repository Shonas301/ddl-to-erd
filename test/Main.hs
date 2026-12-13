module Main (main) where

import Golden qualified
import Injection qualified
import Scaling qualified
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = do
    golden <- Golden.tests
    defaultMain (testGroup "ddl-to-erd" [golden, Injection.tests, Scaling.tests])

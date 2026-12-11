module Main (main) where

import Golden qualified
import Test.Tasty (defaultMain)

main :: IO ()
main = Golden.tests >>= defaultMain

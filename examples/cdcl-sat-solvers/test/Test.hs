module Main
  ( main
  )
where

import CDCL.WidgetsSpec (test_cdcl)
import Test.Tasty       (defaultMain)

main :: IO ()
main = defaultMain test_cdcl

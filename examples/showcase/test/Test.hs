module Main
  ( main
  )
where

import Showcase.WidgetsSpec (test_showcase)
import Test.Tasty           (defaultMain)

main :: IO ()
main = defaultMain test_showcase

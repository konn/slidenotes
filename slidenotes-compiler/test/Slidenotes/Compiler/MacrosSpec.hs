{-# LANGUAGE OverloadedStrings #-}

module Slidenotes.Compiler.MacrosSpec
  ( test_macros
  )
where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Compiler.Macros (builtinKaTeXMacros, parseStyMacros)

test_macros :: TestTree
test_macros =
  testGroup
    "Slidenotes.Compiler.Macros"
    [ testCase "parses newcommand, renewcommand, optional arity, and DeclareMathOperator" $ do
        let sty =
              T.unlines
                [ "% comment with \\newcommand{\\ignored}{nope}"
                , "\\newcommand{\\N}{\\mathbf{N}}"
                , "\\newcommand*{\\kw}[1]{\\mathbf{#1}}"
                , "\\renewcommand{\\pair}[2]{\\langle #1, #2 \\rangle}"
                , "\\DeclareMathOperator{\\dom}{dom}"
                , "\\DeclareMathOperator*{\\lub}{\\bigsqcup}"
                ]
            parsed = parseStyMacros sty
        Map.lookup "\\N" parsed @?= Just "\\mathbf{N}"
        Map.lookup "\\kw" parsed @?= Just "\\mathbf{#1}"
        Map.lookup "\\pair" parsed @?= Just "\\langle #1, #2 \\rangle"
        Map.lookup "\\dom" parsed @?= Just "\\operatorname{dom}"
        Map.lookup "\\lub" parsed @?= Just "\\operatorname*{\\bigsqcup}"
        Map.member "\\ignored" parsed @?= False
    , testCase "ships built-in KaTeX animation and Magic Move helper macros" $ do
        assertBool "\\click present" (Map.member "\\click" builtinKaTeXMacros)
        assertBool "\\anim present" (Map.member "\\anim" builtinKaTeXMacros)
        assertBool "\\hl present" (Map.member "\\hl" builtinKaTeXMacros)
        assertBool "\\move present" (Map.member "\\move" builtinKaTeXMacros)
        assertBool "\\mark present" (Map.member "\\mark" builtinKaTeXMacros)
    ]

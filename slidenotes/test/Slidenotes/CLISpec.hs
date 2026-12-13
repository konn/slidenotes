module Slidenotes.CLISpec
  ( test_cli
  )
where

import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Slidenotes.CLI (Command (..), formatDiagnostic, parserInfo)
import Slidenotes.CLI.Scaffold (InitOptions (..))
import Slidenotes.Compiler (CompileDiagnostic (..), DiagSeverity (..))

test_cli :: TestTree
test_cli =
  testGroup
    "Slidenotes.CLI"
    [ testCase "parses build with default out-dir" $
        case execParserPure defaultPrefs parserInfo ["build", "slides.md"] of
          Success cmd -> cmd @?= CmdBuild "slides.md" "dist"
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "parses build with custom -o out-dir" $
        case execParserPure defaultPrefs parserInfo ["build", "slides.md", "-o", "out"] of
          Success cmd -> cmd @?= CmdBuild "slides.md" "out"
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "parses check subcommand" $
        case execParserPure defaultPrefs parserInfo ["check", "slides.md"] of
          Success cmd -> cmd @?= CmdCheck "slides.md"
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "parses init --with-haskell subcommand" $
        case execParserPure defaultPrefs parserInfo ["init", "my-talk", "--with-haskell", "--title", "FRP Talk"] of
          Success cmd ->
            cmd
              @?= CmdInit
                InitOptions
                  { targetDir = "my-talk"
                  , deckTitle = "FRP Talk"
                  , withHaskell = True
                  }
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "parses add-widgets subcommand" $
        case execParserPure defaultPrefs parserInfo ["add-widgets", "my-talk"] of
          Success cmd -> cmd @?= CmdAddWidgets "my-talk"
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "parses serve and export-pdf subcommands" $ do
        case execParserPure defaultPrefs parserInfo ["serve", "slides.md", "-p", "4040"] of
          Success cmd -> cmd @?= CmdServe "slides.md" "dist" "0.0.0.0" 4040
          other -> assertFailure ("Expected Success, got: " <> show other)
        case execParserPure defaultPrefs parserInfo ["export-pdf", "slides.md", "-o", "out.pdf", "--with-clicks"] of
          Success cmd -> cmd @?= CmdExportPdf "slides.md" "out.pdf" True
          other -> assertFailure ("Expected Success, got: " <> show other)
    , testCase "formats slide diagnostic with 1-based slide index" $
        let diag =
              CompileDiagnostic
                { severity = DiagWarning
                , slide = Just 2
                , message = "Unknown attribute"
                }
         in formatDiagnostic diag @?= "[WARN] (slide 3) Unknown attribute"
    ]

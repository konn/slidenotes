module Slidenotes.Core.ManifestSpec
  ( test_manifest
  )
where

import Data.Aeson (eitherDecode, encode)
import Data.Map.Strict qualified as Map
import Test.Falsify (assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import Slidenotes.Core.Manifest
import Slidenotes.Core.Types

test_manifest :: TestTree
test_manifest =
  testGroup
    "Slidenotes.Core.Manifest"
    [ testProperty "DeckManifest: JSON decode . encode == Right" $ do
        nSlides <- gen (Gen.int (Range.inclusive (0, 10)))
        clicks <- gen (Gen.int (Range.inclusive (0, 12)))
        hasNotes <- gen (Gen.bool False)
        let slides =
              [ SlideMeta
                  { index = SlideIndex i
                  , title = if i == 0 then Just "Cover" else Nothing
                  , layout = if i == 0 then "cover" else "default"
                  , transition = if even i then Just TransitionFade else Just TransitionMagicMove
                  , transitionOut = Nothing
                  , clicksTotal = clicks
                  , classes = ["roomy"]
                  , hasNotes
                  , widgets = ["DerivationTree"]
                  }
              | i <- [0 .. nSlides - 1]
              ]
            manifest =
              DeckManifest
                { schemaVersion = currentManifestSchemaVersion
                , config = defaultDeckConfig
                , slides
                , macros = Map.fromList [("\\N", "\\mathbf{N}"), ("\\kw", "\\mathbf{#1}")]
                }
        assert (P.eq .$ ("expected", Right manifest) .$ ("actual", eitherDecode (encode manifest)))
    ]

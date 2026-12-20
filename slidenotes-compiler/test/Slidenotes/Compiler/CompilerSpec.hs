module Slidenotes.Compiler.CompilerSpec
  ( test_compiler
  )
where

import Data.ByteString.Lazy qualified as BSL
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import System.FilePath ((</>))
import Test.Falsify (assert, gen, (.$))
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit
  ( assertBool
  , assertFailure
  , testCase
  , (@?=)
  )
import Text.Pandoc.Definition (Block (..), Inline (..), Pandoc (..))

import Slidenotes.Compiler
import Slidenotes.Compiler.Config (parseTomlConfig)
import Slidenotes.Compiler.Pandoc (resolveExtensions, splitDeckMarkdown)
import Slidenotes.Core.Manifest (DeckManifest (..), SlideMeta (..))
import Slidenotes.Core.Types

test_compiler :: TestTree
test_compiler =
  testGroup
    "Slidenotes.Compiler"
    [ testProperty "splitDeckMarkdown never splits on --- inside fenced code blocks" $ do
        n <- gen (Gen.int (Range.inclusive (1, 5)))
        let body =
              T.unlines $
                ["# Code Slide", "```yaml"]
                  <> replicate n "---"
                  <> ["key: val", "```"]
            slides = splitDeckMarkdown body
        assert (P.eq .$ ("expected", 1) .$ ("actual", length slides))
    , testCase "parses TOML deck config including lists, markdown extensions, and shortcuts" $ do
        let toml =
              T.unlines
                [ "[deck]"
                , "title = \"Test Deck\""
                , "theme = \"chalkboard\""
                , "canvas_width = 1280"
                , "transition = \"swap\""
                , ""
                , "[deck.lists]"
                , "incremental = true"
                , "depth = 3"
                , "animation = \"wipe-right\""
                , ""
                , "[markdown]"
                , "extensions = [\"+emoji\", \"-smart\"]"
                , ""
                , "[shortcuts]"
                , "repeat_initial_ms = 200"
                , "repeat_interval_ms = 50"
                , ""
                , "[shortcuts.bindings]"
                , "toggle_overview = [\"o\", \"DoubleTapCenter\"]"
                , "prev_step = [\"ArrowLeft\", \"SwipeLeft\"]"
                ]
        case parseTomlConfig toml of
          Left err -> assertFailure (T.unpack err)
          Right cfg -> do
            cfg.title @?= "Test Deck"
            cfg.theme @?= "chalkboard"
            cfg.canvasWidth @?= 1280
            cfg.transition @?= TransitionSwap
            cfg.lists.incremental @?= True
            cfg.lists.depth @?= ListDepthLimit 3
            cfg.lists.animation @?= AnimWipeRight
            cfg.markdown.extensions @?= ["+emoji", "-smart"]
            cfg.shortcuts.repeatInitialMs @?= 200
            cfg.shortcuts.repeatIntervalMs @?= 50
            Map.lookup ActToggleOverview cfg.shortcuts.bindings
              @?= Just ["o", "DoubleTapCenter"]
            Map.lookup ActPrevStep cfg.shortcuts.bindings
              @?= Just ["ArrowLeft", "SwipeLeft"]
            assertBool
              "reassigned SwipeLeft pruned from default next_step"
              ( not
                  ( "SwipeLeft"
                      `elem` Map.findWithDefault [] ActNextStep cfg.shortcuts.bindings
                  )
              )
    , testCase "resolves configurable Pandoc extensions and rejects unknown names" $ do
        assertBool "valid extensions accepted" (either (const False) (const True) (resolveExtensions ["+emoji", "-smart"]))
        assertBool "invalid extension rejected" (isLeft (resolveExtensions ["+definitely_not_a_pandoc_ext"]))
    , testCase "4-level cascading incremental list policy & attribute lifting" $ do
        let md =
              T.unlines
                [ "---"
                , "title: Policy Test"
                , "incremental: true"
                , "---"
                , ""
                , "# Slide 1"
                , ""
                , "- [Always shown]{.always}"
                , "- [Drops second]{.drop click=2}"
                , "- [Pops first]{.pop click=1}"
                , "- Wipes third []{.wipe-right click=3}"
                , ""
                , "---"
                , "incremental: false"
                , "---"
                , ""
                , "# Slide 2"
                , ""
                , "- Static A"
                , "- Static B"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            let slides = cr.manifest.slides
            length slides @?= 2
            case slides of
              [s1, s2] -> do
                s1.clicksTotal @?= 3
                s2.clicksTotal @?= 0
                assertBool "lifted data-anim=drop on li" ("<li" `T.isInfixOf` cr.html && "data-anim=\"drop\"" `T.isInfixOf` cr.html)
                assertBool "lifted data-anim=pop on li" ("data-anim=\"pop\"" `T.isInfixOf` cr.html)
                assertBool "lifted data-anim=wipe-right on li" ("data-anim=\"wipe-right\"" `T.isInfixOf` cr.html)
              _ -> assertFailure "Expected exactly 2 slides"
    , testCase "markdown_in_html_blocks parses Markdown inside raw HTML by default" $ do
        let md =
              T.unlines
                [ "# Raw HTML Markdown"
                , ""
                , "<div class=\"custom-box\">**Bold** and $x^2$</div>"
                , ""
                , "```{=html}"
                , "<div>**Literal**</div>"
                , "```"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            assertBool "bold parsed inside raw html" ("<strong>Bold</strong>" `T.isInfixOf` cr.html)
            assertBool "math preserved inside raw html" ("sn-math-inline" `T.isInfixOf` cr.html)
            assertBool "raw html block opts out" ("**Literal**" `T.isInfixOf` cr.html)
    , testCase "runs pluggable Haskell Pandoc filters before slide lowering" $ do
        let uppercaseFilter = HaskellFilter $ \(Pandoc m bs) ->
              pure (Right (Pandoc m (map shout bs)))
            shout (Para [Str t]) = Para [Str (T.toUpper t)]
            shout b = b
            opts =
              CompileOptions
                { baseDir = defaultCompileOptions.baseDir
                , baseConfig = defaultCompileOptions.baseConfig
                , filters = [uppercaseFilter]
                }
        res <- compileDeckText opts "hello"
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> assertBool "filter ran" ("HELLO" `T.isInfixOf` cr.html)
    , testCase "handles widgets with inline slots, overlays, fragments, and speaker notes" $ do
        let md =
              T.unlines
                [ "# Widget Slide"
                , ""
                , "::: {.widget name=\"EasingCurve\" steps=3}"
                , "::: {.slot name=\"caption\"}"
                , "**Smooth** forward easing."
                , ":::"
                , "::: {.overlay top=\"8px\" right=\"12px\"}"
                , "$1 - (1 - t)^3$"
                , ":::"
                , ":::"
                , ""
                , "::: {#side-note .fragment}"
                , "Indirect **fragment** body."
                , ":::"
                , ""
                , "::: notes"
                , "Remember to demo step-back snap."
                , ":::"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            case cr.manifest.slides of
              [s1] -> do
                s1.clicksTotal @?= 3
                s1.hasNotes @?= True
                s1.widgets @?= ["EasingCurve"]
                assertBool "caption slot template" ("data-slot=\"caption\"" `T.isInfixOf` cr.html)
                assertBool "overlay rendered" ("sn-widget-overlay" `T.isInfixOf` cr.html)
                assertBool "fragment template emitted" ("id=\"sn-frag-side-note\"" `T.isInfixOf` cr.html)
                assertBool "notes template emitted" ("sn-notes-template" `T.isInfixOf` cr.html)
              _ -> assertFailure "Expected 1 slide"
    , testCase "extracts slide titles from h1, h2, h3, and div-wrapped headings" $ do
        let md =
              T.unlines
                [ "# Cover Section"
                , ""
                , "---"
                , ""
                , "## Normal Content Slide"
                , ""
                , "Body text."
                , ""
                , "---"
                , ""
                , "::: {.compact}"
                , "### Sub-Heading Slide"
                , ":::"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr ->
            map (.title) cr.manifest.slides
              @?= [ Just "Cover Section"
                  , Just "Normal Content Slide"
                  , Just "Sub-Heading Slide"
                  ]
    , testCase "lowers .columns, .pin, and TikZ-style .connect / .ring overlays" $ do
        let md =
              T.unlines
                [ "# Layout & Anchors"
                , ""
                , "::: {.columns ratio=\"2:3\" gap=32}"
                , "::: {.column}"
                , "[Left box]{#lhs}"
                , ":::"
                , "::: {.column width=60%}"
                , "Right box"
                , ":::"
                , ":::"
                , ""
                , "::: {#note .pin x=680 y=360 w=240 anchor=center .pop click=1}"
                , "Pinned callout"
                , ":::"
                , ""
                , "::: {.connect from=\"#lhs.south\" to=\"#note.west\" bend=25 arrow=end color=red .draw click=2}"
                , "Evaluates to"
                , ":::"
                , ""
                , "::: {.ring target=\"#lhs\" shape=ellipse pad=6 .draw click=1}"
                , ":::"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            case cr.manifest.slides of
              [s1] -> do
                s1.clicksTotal @?= 2
                assertBool "grid columns" ("sn-columns-grid" `T.isInfixOf` cr.html)
                assertBool "ratio converted to fr" ("grid-template-columns:2fr 3fr" `T.isInfixOf` cr.html)
                assertBool "pin positioned in logical px" ("left:680px;top:360px;width:240px;translate:-50% -50%" `T.isInfixOf` cr.html)
                assertBool "connector data attrs" ("sn-connector" `T.isInfixOf` cr.html && "data-from=\"#lhs.south\"" `T.isInfixOf` cr.html && "data-bend=\"25\"" `T.isInfixOf` cr.html)
                assertBool "ring data attrs" ("sn-ring" `T.isInfixOf` cr.html && "data-target=\"#lhs\"" `T.isInfixOf` cr.html)
              _ -> assertFailure "Expected 1 slide"
    , testCase "splitDeckMarkdown does not mistake heading+bullet slides for YAML frontmatter" $ do
        let md =
              T.unlines
                [ "# Cover"
                , ""
                , "---"
                , ""
                , "## DPLL: CDCL Ancestor"
                , ""
                , "- First point: detail"
                , "- Second point"
                , ""
                , "---"
                , "transition: fade"
                , "---"
                , ""
                , "## Next Slide"
                ]
        let slides = splitDeckMarkdown md
        length slides @?= 3
        case slides of
          [(_, b0), (fm1, b1), (fm2, _)] -> do
            assertBool "cover body" ("# Cover" `T.isInfixOf` b0)
            fm1 @?= Nothing
            assertBool "bullet slide body preserved" ("## DPLL: CDCL Ancestor" `T.isInfixOf` b1)
            assertBool "third slide frontmatter parsed" (fm2 == Just "transition: fade\n")
          _ -> assertFailure "Expected 3 slides"
    , testCase "lowers inline math inside tables, strong/emph, and definition lists to .sn-math" $ do
        let md =
              T.unlines
                [ "## Table Math"
                , ""
                , "| Step | Formula | Trail |"
                , "|---|---|---|"
                , "| $\\Decide\\; 1$ | **$\\widebar{1}, 2$** | $\\dec{1}$ |"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            assertBool "table cell math lowered to sn-math" ("sn-math sn-math-inline" `T.isInfixOf` cr.html)
            assertBool "Decide macro preserved inside sn-math" ("\\Decide\\; 1" `T.isInfixOf` cr.html)
            assertBool "no fallback Pandoc math inline span left" (not ("class=\"math inline\"" `T.isInfixOf` cr.html))
    , testCase "speaker notes lower Markdown and math without inheriting incremental clicks" $ do
        let md =
              T.unlines
                [ "---"
                , "incremental: true"
                , "---"
                , ""
                , "## Incremental Slide"
                , ""
                , "- Slide point A"
                , "- Slide point B"
                , ""
                , "::: notes"
                , "- Note item 1 with $x^2 + y^2$"
                , "- Note item 2 with **bold**"
                , ":::"
                , ""
                , "<!--"
                , "HTML comment note with $\\alpha + \\beta$"
                , "-->"
                ]
        res <- compileDeckText defaultCompileOptions md
        case res of
          Left err -> assertFailure (T.unpack err)
          Right cr -> do
            case cr.manifest.slides of
              [s1] -> do
                s1.clicksTotal @?= 2
                s1.hasNotes @?= True
                let (_, afterNotes) = T.breakOn "sn-notes-template" cr.html
                    (notesSection, _) = T.breakOn "</template>" afterNotes
                assertBool "notes template emitted" (not (T.null notesSection))
                assertBool "notes markdown bold rendered" ("<strong>bold</strong>" `T.isInfixOf` notesSection)
                assertBool "notes math lowered to sn-math" ("sn-math sn-math-inline" `T.isInfixOf` notesSection)
                assertBool "html comment math lowered to sn-math" ("\\alpha + \\beta" `T.isInfixOf` notesSection)
                assertBool "notes bullets are not incremental clicks" (not ("sn-click" `T.isInfixOf` notesSection))
              _ -> assertFailure "Expected 1 slide"
    , goldenVsStringDiff
        "golden: welcome.md -> prerendered static HTML"
        (\ref new -> ["diff", "-u", ref, new])
        ("test" </> "golden" </> "welcome.golden.html")
        ( do
            let inputPath = "test" </> "golden" </> "welcome.md"
            rawMd <- TIO.readFile inputPath
            res <- compileDeckText defaultCompileOptions rawMd
            case res of
              Left err -> fail (T.unpack err)
              Right cr -> do
                assertBool
                  "emitted skylighting CSS block"
                  ("<style id=\"sn-highlight-css\">" `T.isInfixOf` cr.html)
                pure
                  ( BSL.fromStrict
                      (TE.encodeUtf8 (normalizeSkylightingCss cr.html))
                  )
        )
    ]

-- | Replace the upstream @skylighting-format-blaze-html@ stylesheet body inside
-- @\<style id=\"sn-highlight-css\"\>@ with a stable marker so golden tests do
-- not break on minor CSS selector tweaks between skylighting releases.
normalizeSkylightingCss :: T.Text -> T.Text
normalizeSkylightingCss html =
  let openTag = "<style id=\"sn-highlight-css\">"
      closeTag = "</style>"
   in case T.breakOn openTag html of
        (before, rest)
          | T.null rest -> html
          | otherwise ->
              let afterOpen = T.drop (T.length openTag) rest
                  (_, afterClose) = T.breakOn closeTag afterOpen
               in before <> openTag <> "/* skylighting-css */" <> afterClose

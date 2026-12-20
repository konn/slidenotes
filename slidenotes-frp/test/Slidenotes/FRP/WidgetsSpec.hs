{-# LANGUAGE PatternSynonyms #-}

module Slidenotes.FRP.WidgetsSpec
  ( test_widgets
  )
where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Graphics.Svg ((<<-))
import Graphics.Svg qualified as Svg
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Geometry (pattern Point)
import Slidenotes.Core.Types (StepDirection (..))
import Slidenotes.FRP.Scene
import Slidenotes.FRP.StepCanvas (holdStep, pairWithFrame, runWidgetFrames)
import Slidenotes.FRP.Types
import Slidenotes.FRP.Widgets

test_widgets :: TestTree
test_widgets =
  testGroup
    "Slidenotes.FRP.Widgets"
    [ testCase "Scene renders both SVG and Canvas 2D operations" $ do
        let sc =
              withStroke "#2563eb" (arrow (Point 10 20) (Point 100 80))
                <> withFill "#e11d48" (circle (Point 100 80) 8)
                <> label (Point 55 40) "step"
            svg = renderSceneSvg 200 120 sc
            ops = sceneToCanvasOps sc
        assertBool "contains svg element" ("<svg " `T.isInfixOf` svg)
        assertBool "contains arrow marker" ("sn-frp-arrow" `T.isInfixOf` svg)
        assertBool "emits 3 canvas ops" (length ops == 3)
    , testCase "defaultWidgetRegistry provides all generic core widgets" $ do
        let required =
              [ "Box"
              , "Callout"
              , "Agenda"
              , "DerivationTree"
              , "CodeTrace"
              , "StepTable"
              ]
        mapM_
          (\name -> assertBool ("registered: " <> T.unpack name) (Map.member name defaultWidgetRegistry))
          required
        assertBool
          "showcase demo widgets stay out of core registry"
          ( not (Map.member "EasingCurve" defaultWidgetRegistry)
              && not (Map.member "StepGraph" defaultWidgetRegistry)
          )
    , testCase "DerivationTree renders premises, bar, rule, and conclusion" $ do
        let wp =
              WidgetProps
                { props =
                    Map.fromList
                      [ ("premises", "a_1 \\to n_1 | a_2 \\to n_2")
                      , ("conclusion", "a_1 + a_2 \\to n_1 + n_2")
                      , ("rule", "(R-Add)")
                      ]
                , slots = Map.empty
                }
            html = renderDerivationTreeWidget wp defaultWidgetFrame
        assertBool "premises rendered" ("sn-deriv-premise" `T.isInfixOf` html)
        assertBool "rule rendered" ("(R-Add)" `T.isInfixOf` html)
    , testCase "CodeTrace widget MSF steps deterministically across clicks" $ do
        case lookupWidget "CodeTrace" defaultWidgetRegistry of
          Nothing -> assertBool "CodeTrace registered" False
          Just factory -> do
            let wp =
                  emptyWidgetProps
                    { props = Map.singleton "states" "x = 1 | x = 2"
                    }
                msf = factory wp
                f0 = defaultWidgetFrame
                f1 = WidgetFrame 1 StepForward 0.25 0.25 400 200 defaultPalette Map.empty []
                outs = runWidgetFrames msf [f0, f1]
            assertBool "2 HTML outputs" (length outs == 2)
            assertBool
              "step 0 renders first state"
              (case outs of (o0 : _) -> "x = 1" `T.isInfixOf` o0; _ -> False)
            assertBool
              "step 1 renders second state"
              (case outs of (_ : o1 : _) -> "x = 2" `T.isInfixOf` o1; _ -> False)
    , testCase "renderDiagram strips conflicting viewBox/width/height and merges classes/styles" $ do
        let opts =
              (interactiveSvgOptions 640 310)
                { fit = SvgFitWidth (Just 250)
                , cssClass = "my-graph"
                , ariaLabel = Just "Demo graph"
                , extraAttrs =
                    [ ("viewBox", "0 0 1 1")
                    , ("width", "9999")
                    , ("height", "9999")
                    , ("class", "extra-cls")
                    , ("style", "cursor:crosshair")
                    ]
                }
            dia =
              canvasPolyline [(10, 20), (300, 150)]
                <> diagramText "ok"
                <> diagramAlignedText 0 0.5 "left"
            rendered = TL.toStrict (Svg.renderText (renderDiagram opts dia))
        assertBool
          "emits single exact viewBox 0.0 0.0 640.0 310.0"
          ( "viewBox=\"0.0 0.0 640.0 310.0\"" `T.isInfixOf` rendered
              && not ("0 0 1 1" `T.isInfixOf` rendered)
          )
        assertBool
          "strips conflicting width/height overrides"
          ( not ("width=\"9999\"" `T.isInfixOf` rendered)
              && not ("height=\"9999\"" `T.isInfixOf` rendered)
              && not ("640.09999" `T.isInfixOf` rendered)
          )
        assertBool
          "attaches interactive data-sn-canvas and touch-action:none"
          ( "data-sn-canvas=\"1\"" `T.isInfixOf` rendered
              && "touch-action:none" `T.isInfixOf` rendered
          )
        assertBool
          "attaches preserveAspectRatio and responsive max-width/max-height"
          ( "preserveAspectRatio=\"xMidYMid meet\"" `T.isInfixOf` rendered
              && "max-width:100%" `T.isInfixOf` rendered
              && "max-height:250.00px" `T.isInfixOf` rendered
          )
        assertBool
          "merges class and style with delimiters"
          ( "class=\"my-graph extra-cls\"" `T.isInfixOf` rendered
              && ";cursor:crosshair;" `T.isInfixOf` rendered
          )
        assertBool
          "sets accessible role and aria-label"
          ( "role=\"img\"" `T.isInfixOf` rendered
              && "aria-label=\"Demo graph\"" `T.isInfixOf` rendered
          )
    , testCase "svgCanvasElement wraps svg-builder nodes with responsive SvgFitBox" $ do
        let opts =
              (canvasSvgOptions 276 312)
                { fit = SvgFitBox (Just 300) (Just 280)
                , cssClass = "sn-ts-svg"
                , ariaLabel = Just "AST"
                }
            body = Svg.circle_ [Svg.Cx_ <<- "50", Svg.Cy_ <<- "50", Svg.R_ <<- "12"]
            rendered = TL.toStrict (Svg.renderText (svgCanvasElement opts body))
        assertBool
          "emits viewBox and preserveAspectRatio"
          ( "viewBox=\"0 0 276.00 312.00\"" `T.isInfixOf` rendered
              && "preserveAspectRatio=\"xMidYMid meet\"" `T.isInfixOf` rendered
          )
        assertBool
          "emits max-width and max-height box containment"
          ( "max-width:min(100%,300.00px)" `T.isInfixOf` rendered
              && "max-height:280.00px" `T.isInfixOf` rendered
          )
    , testCase "low-level renderDiagramCanvas strips raw Svg.ViewBox_ automatically" $ do
        let rendered =
              TL.toStrict
                $ Svg.renderText
                $ renderDiagramCanvas
                  320
                  180
                  [Svg.ViewBox_ <<- "0 0 1 1", Svg.Class_ <<- "safe-cls"]
                  (diagramText "hi")
        assertBool
          "single valid viewBox without concatenation"
          ( "viewBox=\"0.0 0.0 320.0 180.0\"" `T.isInfixOf` rendered
              && not ("0 0 1 1" `T.isInfixOf` rendered)
          )
        assertBool
          "default preserveAspectRatio injected"
          ("preserveAspectRatio=\"xMidYMid meet\"" `T.isInfixOf` rendered)
    , testCase "canvasPoint, pointInPolygon, diagramArrowBetween, svg helpers, and resolveThemeColor" $ do
        canvasPoint (Point 12 34) @?= canvasPt 12 34
        let sq = [Point 0 0, Point 10 0, Point 10 10, Point 0 10]
        pointInPolygon sq (Point 5 5) @?= True
        pointInPolygon sq (Point 15 5) @?= False
        pointInPolygon [Point 0 0, Point 10 10] (Point 5 5) @?= False
        svgPointsAttr [Point 1 2, Point 3.5 4] @?= "1.00,2.00 3.50,4.00"
        let mkHtml = TL.toStrict (Svg.renderText (svgArrowMarker "m1" "#ff0000"))
        assertBool "svgArrowMarker emits id and fill" ("id=\"m1\"" `T.isInfixOf` mkHtml && "fill=\"#ff0000\"" `T.isInfixOf` mkHtml)
        let arrDia =
              diagramArrowBetween
                (defaultDiagramArrowStyle (parseCssColour defaultPalette.accent))
                  { headGap = 4
                  , tailGap = 4
                  , dashPattern = [4, 2]
                  }
                (canvasPt 10 10)
                (canvasPt 90 10)
            arrSvg = TL.toStrict (Svg.renderText (renderDiagram (canvasSvgOptions 100 40) arrDia))
        assertBool "diagramArrowBetween renders SVG path" ("<path" `T.isInfixOf` arrSvg)
        resolveThemeColor defaultPalette "green" @?= defaultPalette.green
        resolveThemeColor defaultPalette "danger" @?= defaultPalette.red
        resolveThemeColor defaultPalette "#123456" @?= "#123456"
        let paired = holdStep (* 10) `pairWithFrame` (\n fr -> n + round fr.width)
        runWidgetFrames paired [defaultWidgetFrame{click = 2, width = 100}] @?= [120]
    ]

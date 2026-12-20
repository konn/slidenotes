{-# LANGUAGE PatternSynonyms #-}

module Slidenotes.FRP.Canvas2DSpec
  ( test_canvas2d
  )
where

import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as T
import Diagrams.Prelude ((#))
import Diagrams.Prelude qualified as D
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Slidenotes.Core.Geometry (pattern Point)
import Slidenotes.FRP.Canvas2D
  ( Canvas2DCmd (..)
  , Canvas2DFrame (..)
  , CanvasDiagram
  , InteractiveDiagram
  , Last (..)
  , canvasDiagramHtml
  , hitTestCanvas
  , noHit
  , renderCanvas2D
  , sampleCanvas
  , tagHit
  )
import Slidenotes.FRP.Interaction
  ( HoverPinState (..)
  , activeHoverPin
  , applyHoverPinWithHitTest
  , emptyHoverPin
  )
import Slidenotes.FRP.Scene
  ( canvasMoveTo
  , canvasPolyline
  , canvasSvgOptions
  , diagramText
  , interactiveSvgOptions
  , parseCssColour
  , renderHtml
  )
import Slidenotes.FRP.Types (WidgetEvent (..))

test_canvas2d :: TestTree
test_canvas2d =
  testGroup
    "Slidenotes.FRP.Canvas2D"
    [ testCase "renderCanvas2D emits expected drawing commands and round-trips JSON" $ do
        let blue = parseCssColour "#2563eb"
            slate = parseCssColour "#0f172a"
            red = parseCssColour "#e11d48"
            dia :: CanvasDiagram
            dia =
              (D.circle 24 # D.fc blue # D.lc slate # D.lwL 2 # canvasMoveTo 80 60)
                <> (canvasPolyline [(20, 140), (140, 140), (220, 100)] # D.lc red # D.lwL 2 # D.dashingL [6, 4] 0)
                <> (diagramText "Hello Canvas" # D.fc slate # canvasMoveTo 160 40)
            frame :: Canvas2DFrame
            frame = renderCanvas2D (canvasSvgOptions 320 200) dia
            cmds = frame.commands
        frame.width @?= 320
        frame.height @?= 200
        assertBool "emits non-empty commands" (not (null cmds))
        assertBool "contains C2BeginPath" (C2BeginPath `elem` cmds)
        assertBool
          "contains C2Fill"
          (any (\case C2Fill _ -> True; _ -> False) cmds)
        assertBool "contains C2Stroke" (C2Stroke `elem` cmds)
        assertBool
          "contains C2SetLineDash with non-empty pattern"
          (any (\case C2SetLineDash ds _ -> not (null ds); _ -> False) cmds)
        assertBool
          "contains C2FillText with label"
          (any (\case C2FillText txt _ _ -> txt == "Hello Canvas"; _ -> False) cmds)
        Aeson.eitherDecode (Aeson.encode frame) @?= Right frame
    , testCase "QDiagram hit-testing respects front-most Last Text z-order, canvasMoveTo, and noHit" $ do
        let frontCircle :: InteractiveDiagram (Last Text)
            frontCircle = tagHit "front" (D.circle 30 # canvasMoveTo 100 100)
            backCircle :: InteractiveDiagram (Last Text)
            backCircle = tagHit "back" (D.circle 30 # canvasMoveTo 120 100)
            bgRect :: InteractiveDiagram (Last Text)
            bgRect = noHit (D.rect 300 200 # canvasMoveTo 150 100)
            scene = frontCircle <> backCircle <> bgRect
            swapped = backCircle <> frontCircle <> bgRect
            movedBadge :: InteractiveDiagram (Last Text)
            movedBadge = tagHit "badge" (D.rect 40 20 # canvasMoveTo 220 45)
        -- Overlapping region: left-most (<>) front diagram wins in Last Text z-order
        sampleCanvas scene (Point 110 100) @?= Last (Just "front")
        hitTestCanvas scene (Point 110 100) @?= Just "front"
        hitTestCanvas swapped (Point 110 100) @?= Just "back"
        -- Non-overlapping regions of each circle
        hitTestCanvas scene (Point 80 100) @?= Just "front"
        hitTestCanvas scene (Point 140 100) @?= Just "back"
        -- Inside noHit background rectangle and outside all shapes
        sampleCanvas scene (Point 10 10) @?= Last Nothing
        hitTestCanvas scene (Point 10 10) @?= Nothing
        hitTestCanvas scene (Point 500 500) @?= Nothing
        -- Asymmetric translated shape verifies top-left canvas Y-flip
        hitTestCanvas movedBadge (Point 220 45) @?= Just "badge"
        hitTestCanvas movedBadge (Point 235 50) @?= Just "badge"
        hitTestCanvas movedBadge (Point 220 (-45)) @?= Nothing
        hitTestCanvas movedBadge (Point 45 220) @?= Nothing
        hitTestCanvas movedBadge (Point 0 0) @?= Nothing
    , testCase "canvasDiagramHtml emits interactive canvas attributes and command payload" $ do
        let dia :: CanvasDiagram
            dia = D.circle 20 # D.fc (parseCssColour "#2563eb") # canvasMoveTo 100 100
            interactiveHtml = renderHtml (canvasDiagramHtml (interactiveSvgOptions 480 260) dia)
            staticHtml = renderHtml (canvasDiagramHtml (canvasSvgOptions 480 260) dia)
        assertBool "emits <canvas element" ("<canvas" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-canvas-2d=\"1\"" ("data-sn-canvas-2d=\"1\"" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-canvas=\"1\"" ("data-sn-canvas=\"1\"" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-canvas-hover=\"1\"" ("data-sn-canvas-hover=\"1\"" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-w" ("data-sn-w=\"480.00\"" `T.isInfixOf` interactiveHtml)
        assertBool "caps max-width to preserve canvas aspect ratio" ("max-width:min(100%,480.00px)" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-h" ("data-sn-h=\"260.00\"" `T.isInfixOf` interactiveHtml)
        assertBool "sets data-sn-cmds" ("data-sn-cmds=\"" `T.isInfixOf` interactiveHtml)
        assertBool
          "non-interactive canvas omits pointer capture attributes"
          ( "data-sn-canvas-2d=\"1\"" `T.isInfixOf` staticHtml
              && not ("data-sn-canvas=\"1\"" `T.isInfixOf` staticHtml)
              && not ("data-sn-canvas-hover=\"1\"" `T.isInfixOf` staticHtml)
          )
    , testCase "applyHoverPinWithHitTest handles hover, leave, and click pin toggle" $ do
        let scene :: InteractiveDiagram (Last Text)
            scene =
              tagHit "front" (D.circle 30 # canvasMoveTo 100 100)
                <> tagHit "back" (D.circle 30 # canvasMoveTo 120 100)
            hitFn = hitTestCanvas scene
            st0 = emptyHoverPin
            st1 = applyHoverPinWithHitTest hitFn (WEPointerHover (Just (Point 110 100))) st0
            st2 = applyHoverPinWithHitTest hitFn (WEPointerHover (Just (Point 10 10))) st1
            st3 = applyHoverPinWithHitTest hitFn (WEPointerHover (Just (Point 140 100))) st2
            st4 = applyHoverPinWithHitTest hitFn (WEPointerHover Nothing) st3
            st5 = applyHoverPinWithHitTest hitFn (WEPointerDown (Point 110 100)) st4
            st6 = applyHoverPinWithHitTest hitFn (WEPointerDown (Point 10 10)) st5
            st7 = applyHoverPinWithHitTest hitFn (WEPointerDown (Point 140 100)) st6
            st8 = applyHoverPinWithHitTest hitFn (WEPointerDown (Point 140 100)) st7
        st1 @?= HoverPinState{hovered = Just "front", pinned = Nothing}
        activeHoverPin st1 @?= Just "front"
        st2 @?= HoverPinState{hovered = Nothing, pinned = Nothing}
        st3 @?= HoverPinState{hovered = Just "back", pinned = Nothing}
        st4 @?= HoverPinState{hovered = Nothing, pinned = Nothing}
        st5 @?= HoverPinState{hovered = Nothing, pinned = Just "front"}
        activeHoverPin st5 @?= Just "front"
        st6 @?= HoverPinState{hovered = Nothing, pinned = Just "front"}
        st7 @?= HoverPinState{hovered = Nothing, pinned = Just "back"}
        st8 @?= HoverPinState{hovered = Nothing, pinned = Nothing}
        activeHoverPin st8 @?= Nothing
    ]

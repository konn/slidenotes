module Slidenotes.Compiler.Html
  ( renderDeckHtml
  )
where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Lazy qualified as TL
import Text.Blaze.Html.Renderer.Text qualified as BlazeText
import Text.Blaze.Html5 (Html, (!))
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Blaze.Internal qualified as BI

import Slidenotes.Compiler.Internal.IR (CompiledDeck (..), CompiledSlide (..))
import Slidenotes.Core.Manifest (DeckManifest (..), SlideMeta (..))
import Slidenotes.Core.Types
  ( DeckConfig (..)
  , FontConfig (..)
  , SlideIndex (..)
  , renderSlideTransition
  )

-- | Render a 'CompiledDeck' to a standalone prerendered HTML document containing
-- slide @\<template\>@ elements, speaker-note @\<template\>@ elements, fragment
-- @\<template\>@ elements, syntax highlighting CSS, print styles, and the thin
-- inline JSON 'DeckManifest'.
renderDeckHtml :: CompiledDeck -> Text
renderDeckHtml deck =
  TL.toStrict (BlazeText.renderHtml (deckDocument deck))

deckDocument :: CompiledDeck -> Html
deckDocument deck =
  let cfg = deck.manifest.config
      manifestJson =
        escapeScriptJson
          (TE.decodeUtf8 (BSL.toStrict (Aeson.encode deck.manifest)))
   in H.docTypeHtml ! A.lang "en" $ do
        H.head $ do
          H.meta ! A.charset "utf-8"
          H.meta
            ! A.name "viewport"
            ! A.content
              "width=device-width, initial-scale=1, viewport-fit=cover"
          H.title (H.toHtml cfg.title)
          H.link ! A.rel "stylesheet" ! A.href "base.css"
          H.link ! A.rel "stylesheet" ! A.href "theme.css"
          H.link
            ! A.rel "stylesheet"
            ! A.href
              "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css"
          H.style ! A.id "sn-theme-vars" $
            H.preEscapedToHtml (renderThemeVarsCss cfg)
          H.style ! A.id "sn-highlight-css" $
            H.preEscapedToHtml deck.highlightCss
          H.style ! A.id "sn-print-css" $
            H.preEscapedToHtml (renderPrintCss cfg)
          mapM_ (\css -> H.style (H.preEscapedToHtml css)) deck.extraCss
        H.body ! dataAttr "theme" cfg.theme ! dataAttr "color-schema" cfg.colorSchema $ do
          H.div ! A.id "sn-app" ! A.class_ "sn-stage" $ mempty
          mapM_ renderSlideTemplate deck.slides
          mapM_ renderFragmentTemplate (Map.toAscList deck.fragments)
          H.script ! A.id "sn-manifest" ! A.type_ "application/json" $
            H.preEscapedToHtml manifestJson
          H.script
            ! A.defer ""
            ! A.src
              "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js"
            $ mempty
          H.script
            ! A.type_ "module"
            ! A.src "runtime/boot.mjs"
            $ mempty

renderSlideTemplate :: CompiledSlide -> Html
renderSlideTemplate slide = do
  let meta = slide.meta
      idxText = T.pack (show meta.index.unSlideIndex)
      clicksText = T.pack (show meta.clicksTotal)
      slideClasses =
        T.unwords ("sn-slide" : ("sn-layout-" <> meta.layout) : meta.classes)
      trAttrs =
        maybe
          mempty
          (\t -> dataAttr "transition" (renderSlideTransition t))
          meta.transition
          <> maybe
            mempty
            (\t -> dataAttr "transition-out" (renderSlideTransition t))
            meta.transitionOut
          <> maybe mempty (\bg -> dataAttr "background" bg) slide.background
  templateEl
    ! A.id (H.toValue ("sn-slide-" <> idxText))
    ! A.class_ "sn-slide-template"
    ! dataAttr "slide" idxText
    ! dataAttr "layout" meta.layout
    ! dataAttr "clicks" clicksText
    ! trAttrs
    $ do
      H.section ! A.class_ (H.toValue slideClasses) ! dataAttr "slide" idxText $ do
        H.preEscapedToHtml slide.bodyHtml
        mapM_ (\css -> H.style (H.preEscapedToHtml css)) slide.scopedCss
  case slide.notesHtml of
    Nothing -> mempty
    Just notesHtml ->
      templateEl
        ! A.class_ "sn-notes-template"
        ! dataAttr "slide" idxText
        $ H.preEscapedToHtml notesHtml

renderFragmentTemplate :: (Text, Text) -> Html
renderFragmentTemplate (fid, html) =
  templateEl
    ! A.id (H.toValue ("sn-frag-" <> fid))
    ! A.class_ "sn-fragment-template"
    ! dataAttr "fragment" fid
    $ H.preEscapedToHtml html

-- | Emit an HTML5 @\<template\>@ element.
-- SAFETY: @blaze-html@ 0.9 does not provide a built-in @template@ combinator;
-- @BI.Parent@ is called with static, well-formed literal tags only.
templateEl :: Html -> Html
templateEl = BI.Parent "template" "<template" "</template>"

dataAttr :: Text -> Text -> H.Attribute
dataAttr k v = H.dataAttribute (H.textTag k) (H.toValue v)

renderThemeVarsCss :: DeckConfig -> Text
renderThemeVarsCss cfg =
  let fonts = cfg.fonts
      w = T.pack (show cfg.canvasWidth)
   in T.unlines
        [ ":root {"
        , "  --sn-canvas-width: " <> w <> "px;"
        , "  --sn-aspect-ratio: " <> cfg.aspectRatio <> ";"
        , "  --sn-font-sans: " <> fonts.sans <> ";"
        , "  --sn-font-serif: " <> fonts.serif <> ";"
        , "  --sn-font-mono: " <> fonts.mono <> ";"
        , "}"
        ]

renderPrintCss :: DeckConfig -> Text
renderPrintCss cfg =
  let w = cfg.canvasWidth
      h = computeCanvasHeight w cfg.aspectRatio
   in T.unlines
        [ "@media print {"
        , "  @page { size: " <> T.pack (show w) <> "px " <> T.pack (show h) <> "px; margin: 0; }"
        , "  body { -webkit-print-color-adjust: exact; print-color-adjust: exact; margin: 0; }"
        , "  .sn-slide { break-after: page; page-break-after: always; }"
        , "  * { animation: none !important; transition: none !important; }"
        , "}"
        ]

computeCanvasHeight :: Int -> Text -> Int
computeCanvasHeight w ratio =
  case T.splitOn "/" (T.strip ratio) of
    [rw, rh]
      | Just (wn :: Double) <- readDouble rw
      , Just (hn :: Double) <- readDouble rh
      , wn > 0 ->
          round (fromIntegral w * hn / wn)
    _ -> round (fromIntegral w * (9.0 / 16.0 :: Double))
  where
    readDouble :: Text -> Maybe Double
    readDouble t = case reads (T.unpack (T.strip t)) of
      [(x, "")] -> Just x
      _ -> Nothing

-- | Prevent a closing @</script>@ sequence inside embedded JSON.
escapeScriptJson :: Text -> Text
escapeScriptJson = T.replace "</" "<\\/"

-- | Pure browser presentation state machine, navigation, shortcut matching,
-- logical viewport scaling, and query/hash routing for @slidenotes-runtime@.
module Slidenotes.Runtime.Model
  ( PrintMode (..)
  , ViewMode (..)
  , Breadcrumb (..)
  , RuntimeState (..)
  , initialRuntimeState
  , currentSlideMeta
  , currentSlideClicks
  , stepForward
  , stepBackward
  , peekPrevSlide
  , skipOrReturn
  , jumpTo
  , applyShortcutAction
  , toggleOverview
  , setViewport
  , normalizeKeyCombo
  , resolveShortcut
  , resolveSwipeAction
  , computeStageScale
  , parseQueryAndHash
  , parseHighlightStepLines
  )
where

import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

import Slidenotes.Core.Manifest (DeckManifest (..), SlideMeta (..))
import Slidenotes.Core.Types
  ( ClickIndex (..)
  , DeckConfig (..)
  , ShortcutAction (..)
  , ShortcutConfig (..)
  , SlideIndex (..)
  , StepDirection (..)
  )

-- | Print-mode expansion policy selected via @?print@ query parameters.
data PrintMode
  = PrintFinal
  | PrintSteps
  deriving (Show, Eq)

-- | Active display mode of the browser runtime.
data ViewMode
  = ModeNormal
  | ModeOverview
  | ModePresenter
  | ModeRemote
  | ModePrint !PrintMode
  deriving (Show, Eq)

-- | Saved navigation target for the @↑@ / @↓@ breadcrumb stack.
data Breadcrumb = Breadcrumb
  { slide :: !SlideIndex
  , click :: !ClickIndex
  }
  deriving (Show, Eq)

-- | Complete Miso model owned exclusively by @slidenotes-runtime@.
data RuntimeState = RuntimeState
  { manifest :: !DeckManifest
  , slide :: !SlideIndex
  , click :: !ClickIndex
  , direction :: !StepDirection
  , mode :: !ViewMode
  , breadcrumbs :: ![Breadcrumb]
  , viewportWidth :: !Double
  , viewportHeight :: !Double
  , laserActive :: !Bool
  , inkActive :: !Bool
  , slideCount :: !Int
  }
  deriving (Show, Eq)

-- | Build an initial 'RuntimeState' from a hydrated 'DeckManifest' and 'ViewMode'.
initialRuntimeState :: DeckManifest -> ViewMode -> RuntimeState
initialRuntimeState manifest mode =
  RuntimeState
    { manifest
    , slide = SlideIndex 0
    , click = ClickIndex 0
    , direction = StepJump
    , mode
    , breadcrumbs = []
    , viewportWidth = fromIntegral manifest.config.canvasWidth
    , viewportHeight = computeLogicalHeight manifest.config
    , laserActive = False
    , inkActive = False
    , slideCount = length manifest.slides
    }

-- | Look up metadata for the currently active slide.
currentSlideMeta :: RuntimeState -> Maybe SlideMeta
currentSlideMeta st = slideMetaAt st.manifest st.slide

slideMetaAt :: DeckManifest -> SlideIndex -> Maybe SlideMeta
slideMetaAt m (SlideIndex idx)
  | idx < 0 = Nothing
  | otherwise = listToMaybe (drop idx m.slides)

-- | Total click count on the currently active slide.
currentSlideClicks :: RuntimeState -> Int
currentSlideClicks st = maybe 0 (.clicksTotal) (currentSlideMeta st)

-- | Advance one click forward; at the end of a slide, move to the next slide
-- at click 0. Preserves 'StepForward' so forward builds/widgets ease smoothly.
stepForward :: RuntimeState -> RuntimeState
stepForward st
  | st.slideCount <= 0 = st
  | st.click.unClickIndex < currentSlideClicks st =
      setNav
        st.slide
        (ClickIndex (st.click.unClickIndex + 1))
        StepForward
        st.breadcrumbs
        st
  | st.slide.unSlideIndex + 1 < st.slideCount =
      setNav
        (SlideIndex (st.slide.unSlideIndex + 1))
        (ClickIndex 0)
        StepForward
        st.breadcrumbs
        st
  | otherwise = st

-- | Step one click backward; at click 0, move to the previous slide at its
-- final click state. Sets 'StepBackward' so animations/widgets snap immediately.
stepBackward :: RuntimeState -> RuntimeState
stepBackward st
  | st.slideCount <= 0 = st
  | st.click.unClickIndex > 0 =
      setNav
        st.slide
        (ClickIndex (st.click.unClickIndex - 1))
        StepBackward
        st.breadcrumbs
        st
  | st.slide.unSlideIndex > 0 =
      let prevIdx = SlideIndex (st.slide.unSlideIndex - 1)
          prevClicks = maybe 0 (.clicksTotal) (slideMetaAt st.manifest prevIdx)
       in setNav prevIdx (ClickIndex prevClicks) StepBackward st.breadcrumbs st
  | otherwise = st

-- | Push the current @(slide, click)@ onto the breadcrumb stack and jump back
-- to the previous slide (fully revealed) for quick review (@↑@).
peekPrevSlide :: RuntimeState -> RuntimeState
peekPrevSlide st
  | st.slide.unSlideIndex <= 0 = st
  | otherwise =
      let prevIdx = SlideIndex (st.slide.unSlideIndex - 1)
          prevClicks = maybe 0 (.clicksTotal) (slideMetaAt st.manifest prevIdx)
          crumb = Breadcrumb{slide = st.slide, click = st.click}
       in setNav
            prevIdx
            (ClickIndex prevClicks)
            StepJump
            (crumb : st.breadcrumbs)
            st

-- | Pop and return to the saved breadcrumb position if present; otherwise skip
-- forward to the next slide at click 0 (@↓@).
skipOrReturn :: RuntimeState -> RuntimeState
skipOrReturn st =
  case st.breadcrumbs of
    (crumb : rest) ->
      let clamped = clampNav st.manifest crumb.slide crumb.click
       in setNav (fst clamped) (snd clamped) StepJump rest st
    []
      | st.slide.unSlideIndex + 1 < st.slideCount ->
          setNav
            (SlideIndex (st.slide.unSlideIndex + 1))
            (ClickIndex 0)
            StepJump
            []
            st
      | otherwise -> st

-- | Jump directly to an arbitrary @(slide, click)@, clamping within deck bounds.
jumpTo :: SlideIndex -> ClickIndex -> RuntimeState -> RuntimeState
jumpTo rawSlide rawClick st
  | st.slideCount <= 0 = st
  | otherwise =
      let (s', c') = clampNav st.manifest rawSlide rawClick
       in setNav s' c' StepJump st.breadcrumbs (setMode ModeNormal st)

-- | Toggle between 'ModeNormal' and 'ModeOverview' (no-op in print/presenter modes).
toggleOverview :: RuntimeState -> RuntimeState
toggleOverview st = case st.mode of
  ModeNormal -> setMode ModeOverview st
  ModeOverview -> setMode ModeNormal st
  _ -> st

-- | Record updated browser viewport dimensions.
setViewport :: Double -> Double -> RuntimeState -> RuntimeState
setViewport
  w
  h
  RuntimeState
    { manifest
    , slide
    , click
    , direction
    , mode
    , breadcrumbs
    , laserActive
    , inkActive
    , slideCount
    } =
    RuntimeState
      { manifest
      , slide
      , click
      , direction
      , mode
      , breadcrumbs
      , viewportWidth = max 1 w
      , viewportHeight = max 1 h
      , laserActive
      , inkActive
      , slideCount
      }

-- | Classify a 2D touch swipe displacement @(dx, dy)@ (in CSS pixels) into a
-- presentation stepping action.
--
-- * Left swipe (@dx <= -42@) or up swipe (@dy <= -42@) advances ('ActNextStep').
-- * Right swipe (@dx >= 42@) or down swipe (@dy >= 42@) rewinds ('ActPrevStep').
-- * Dominant axis decides when diagonal; short gestures below 42px return 'Nothing'.
resolveSwipeAction :: Double -> Double -> Maybe ShortcutAction
resolveSwipeAction dx dy
  | max (abs dx) (abs dy) < 42 = Nothing
  | abs dx >= abs dy = Just (if dx < 0 then ActNextStep else ActPrevStep)
  | otherwise = Just (if dy < 0 then ActNextStep else ActPrevStep)

-- | Apply a resolved 'ShortcutAction' to the presentation state.
applyShortcutAction :: ShortcutAction -> RuntimeState -> RuntimeState
applyShortcutAction act st = case act of
  ActNextStep -> stepForward st
  ActPrevStep -> stepBackward st
  ActPeekPrevSlide -> peekPrevSlide st
  ActSkipOrReturn -> skipOrReturn st
  ActToggleOverview -> toggleOverview st
  ActToggleLaser -> setLaser (not st.laserActive) st
  ActToggleInk -> setInk (not st.inkActive) st
  ActClearInk -> st
  ActOpenPresenter -> st
  ActCustom _ -> st

setNav
  :: SlideIndex
  -> ClickIndex
  -> StepDirection
  -> [Breadcrumb]
  -> RuntimeState
  -> RuntimeState
setNav
  slide
  click
  direction
  breadcrumbs
  RuntimeState
    { manifest
    , mode
    , viewportWidth
    , viewportHeight
    , laserActive
    , inkActive
    , slideCount
    } =
    RuntimeState
      { manifest
      , slide
      , click
      , direction
      , mode
      , breadcrumbs
      , viewportWidth
      , viewportHeight
      , laserActive
      , inkActive
      , slideCount
      }

setMode :: ViewMode -> RuntimeState -> RuntimeState
setMode
  mode
  RuntimeState
    { manifest
    , slide
    , click
    , direction
    , breadcrumbs
    , viewportWidth
    , viewportHeight
    , laserActive
    , inkActive
    , slideCount
    } =
    RuntimeState
      { manifest
      , slide
      , click
      , direction
      , mode
      , breadcrumbs
      , viewportWidth
      , viewportHeight
      , laserActive
      , inkActive
      , slideCount
      }

setLaser :: Bool -> RuntimeState -> RuntimeState
setLaser
  laserActive
  RuntimeState
    { manifest
    , slide
    , click
    , direction
    , mode
    , breadcrumbs
    , viewportWidth
    , viewportHeight
    , inkActive
    , slideCount
    } =
    RuntimeState
      { manifest
      , slide
      , click
      , direction
      , mode
      , breadcrumbs
      , viewportWidth
      , viewportHeight
      , laserActive
      , inkActive
      , slideCount
      }

setInk :: Bool -> RuntimeState -> RuntimeState
setInk
  inkActive
  RuntimeState
    { manifest
    , slide
    , click
    , direction
    , mode
    , breadcrumbs
    , viewportWidth
    , viewportHeight
    , laserActive
    , slideCount
    } =
    RuntimeState
      { manifest
      , slide
      , click
      , direction
      , mode
      , breadcrumbs
      , viewportWidth
      , viewportHeight
      , laserActive
      , inkActive
      , slideCount
      }

clampNav :: DeckManifest -> SlideIndex -> ClickIndex -> (SlideIndex, ClickIndex)
clampNav m (SlideIndex s) (ClickIndex c) =
  let maxSlide = max 0 (length m.slides - 1)
      s' = max 0 (min maxSlide s)
      maxClick = maybe 0 (.clicksTotal) (slideMetaAt m (SlideIndex s'))
      c' = max 0 (min maxClick c)
   in (SlideIndex s', ClickIndex c')

-- | Normalize a browser keyboard event into canonical shortcut syntax
-- (e.g. @"Space"@, @"Shift+d"@, @"ArrowRight"@).
normalizeKeyCombo :: Bool -> Bool -> Bool -> Bool -> Text -> Text
normalizeKeyCombo ctrl alt meta shift rawKey =
  let keyName = case rawKey of
        " " -> "Space"
        "Spacebar" -> "Space"
        k | T.length k == 1 -> T.toLower k
        k -> k
      mods =
        [ m
        | (True, m) <-
            [(ctrl, "Ctrl"), (alt, "Alt"), (meta, "Meta"), (shift, "Shift")]
        ]
   in T.intercalate "+" (mods <> [keyName])

-- | Resolve a canonical key combo string against a 'ShortcutConfig'.
resolveShortcut :: ShortcutConfig -> Text -> Maybe ShortcutAction
resolveShortcut cfg combo =
  let target = T.toLower (T.strip combo)
      matches (_, keys) = any (\k -> T.toLower (T.strip k) == target) keys
   in fst <$> listToMaybe (filter matches (Map.toList cfg.bindings))

-- | Compute logical @(canvasWidth, canvasHeight, uniformScale)@ so the fixed
-- slide canvas fits completely inside the browser viewport without distortion.
computeStageScale :: DeckConfig -> Double -> Double -> (Double, Double, Double)
computeStageScale cfg vw vh =
  let lw = fromIntegral (max 1 cfg.canvasWidth)
      lh = computeLogicalHeight cfg
      sx = max 0.05 (vw / lw)
      sy = max 0.05 (vh / lh)
   in (lw, lh, min sx sy)

computeLogicalHeight :: DeckConfig -> Double
computeLogicalHeight cfg =
  let w = fromIntegral (max 1 cfg.canvasWidth)
   in case T.splitOn "/" (T.strip cfg.aspectRatio) of
        [rw, rh]
          | Just (wn :: Double) <- readMaybe (T.unpack (T.strip rw))
          , Just (hn :: Double) <- readMaybe (T.unpack (T.strip rh))
          , wn > 0
          , hn > 0 ->
              fromIntegral (round (w * hn / wn) :: Int)
        _ -> fromIntegral (round (w * (9.0 / 16.0 :: Double)) :: Int)

-- | Parse browser @location.search@ and @location.hash@ into initial 'ViewMode'
-- and optional @(SlideIndex, ClickIndex)@ target.
--
-- Supports @?print@, @?print&clicks=steps@, @#3@ (1-based slide), and
-- @#s=3&c=2@ (1-based slide, 0-based click).
parseQueryAndHash
  :: Text -> Text -> (ViewMode, Maybe SlideIndex, Maybe ClickIndex)
parseQueryAndHash rawSearch rawHash =
  let qParams = parseParams (T.dropWhile (== '?') (T.strip rawSearch))
      mode
        | any (\(k, _) -> k == "print") qParams =
            case lookup "clicks" qParams of
              Just "steps" -> ModePrint PrintSteps
              _ -> ModePrint PrintFinal
        | any (\(k, _) -> k == "presenter") qParams = ModePresenter
        | any (\(k, _) -> k == "remote") qParams = ModeRemote
        | otherwise = ModeNormal
      hTrim = T.dropWhile (== '#') (T.strip rawHash)
      (mSlide, mClick) =
        case readMaybe (T.unpack hTrim) of
          Just (n :: Int) | n >= 1 -> (Just (SlideIndex (n - 1)), Nothing)
          _ ->
            let hParams = parseParams hTrim
                ms = do
                  v <- lookup "s" hParams `orElse` lookup "slide" hParams
                  n <- readMaybe (T.unpack v)
                  if n >= 1 then Just (SlideIndex (n - 1)) else Nothing
                mc = do
                  v <- lookup "c" hParams `orElse` lookup "click" hParams
                  n <- readMaybe (T.unpack v)
                  if n >= 0 then Just (ClickIndex n) else Nothing
             in (ms, mc)
   in (mode, mSlide, mClick)
  where
    parseParams :: Text -> [(Text, Text)]
    parseParams t
      | T.null t = []
      | otherwise = map splitKV (filter (not . T.null) (T.splitOn "&" t))
    splitKV seg = case T.breakOn "=" seg of
      (k, rest) -> (T.toLower (T.strip k), T.strip (T.drop 1 rest))
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- | Parse a stepped code-highlight specification such as @"all|2-3,5|7"@ at a
-- given 0-based step index. Returns 'Nothing' when all lines should stay
-- un-dimmed (@"all"@ or @"*"@), or @Just lineSet@ for the 1-based highlighted lines.
parseHighlightStepLines :: Text -> Int -> Maybe (Set Int)
parseHighlightStepLines spec stepIdx =
  let steps = T.splitOn "|" spec
   in case steps of
        [] -> Nothing
        _ ->
          let clamped = max 0 (min (length steps - 1) stepIdx)
              part =
                maybe
                  ""
                  (T.toLower . T.strip)
                  (listToMaybe (drop clamped steps))
           in if T.null part || part == "all" || part == "*"
                then Nothing
                else Just (Set.unions (map parseRange (T.splitOn "," part)))
  where
    parseRange :: Text -> Set Int
    parseRange tok =
      let s = T.strip tok
       in case T.splitOn "-" s of
            [single] ->
              maybe Set.empty Set.singleton (readMaybe (T.unpack single))
            [loTxt, hiTxt] ->
              case ( readMaybe (T.unpack (T.strip loTxt))
                   , readMaybe (T.unpack (T.strip hiTxt))
                   ) of
                (Just lo, Just hi) | lo <= hi -> Set.fromList [lo .. hi]
                _ -> Set.empty
            _ -> Set.empty

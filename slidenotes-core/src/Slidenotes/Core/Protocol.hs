{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Slidenotes.Core.Protocol
  ( ClientRole (..)
  , NormalizedPoint
  , mkNormalizedPoint
  , clampNormalizedPoint
  , normalizedX
  , normalizedY
  , CanvasPoint (..)
  , InkTool (..)
  , InkStroke (..)
  , SyncNavPayload (..)
  , LaserMovePayload (..)
  , TimerPayload (..)
  , SyncMessage (..)
  )
where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , withObject
  , withText
  , (.:)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

import Slidenotes.Core.Types (ClickIndex, SlideIndex, StepDirection)

data ClientRole
  = RoleProjector
  | RolePresenter
  | RoleRemote
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON ClientRole where
  toJSON = \case
    RoleProjector -> Aeson.String "projector"
    RolePresenter -> Aeson.String "presenter"
    RoleRemote -> Aeson.String "remote"

instance FromJSON ClientRole where
  parseJSON = withText "ClientRole" $ \case
    "projector" -> pure RoleProjector
    "presenter" -> pure RolePresenter
    "remote" -> pure RoleRemote
    other -> fail ("Unknown ClientRole: " <> T.unpack other)

-- | Normalized slide-space coordinate guaranteed to lie in @[0, 1]^2@.
-- Access coordinates via 'normalizedX' and 'normalizedY'.
-- Intentionally hides its constructor and does not derive 'Generic' so the
-- @[0, 1]^2@ invariant cannot be bypassed.
data NormalizedPoint = NormalizedPoint
  { x :: !Double
  , y :: !Double
  }
  deriving stock (Show, Eq, Ord)

-- | Extract the normalized horizontal coordinate in @[0, 1]@.
normalizedX :: NormalizedPoint -> Double
normalizedX p = p.x

-- | Extract the normalized vertical coordinate in @[0, 1]@.
normalizedY :: NormalizedPoint -> Double
normalizedY p = p.y

mkNormalizedPoint :: Double -> Double -> Either Text NormalizedPoint
mkNormalizedPoint x y
  | isNaN x || isNaN y = Left "NormalizedPoint coordinates must not be NaN"
  | x < 0 || x > 1 || y < 0 || y > 1 =
      Left "NormalizedPoint coordinates must lie in [0, 1]"
  | otherwise = Right NormalizedPoint{x, y}

clampNormalizedPoint :: Double -> Double -> NormalizedPoint
clampNormalizedPoint x y = NormalizedPoint{x = clamp01 x, y = clamp01 y}
  where
    clamp01 v
      | isNaN v = 0
      | v < 0 = 0
      | v > 1 = 1
      | otherwise = v

instance ToJSON NormalizedPoint where
  toJSON p = Aeson.object ["x" .= p.x, "y" .= p.y]

instance FromJSON NormalizedPoint where
  parseJSON = withObject "NormalizedPoint" $ \o -> do
    x <- o .: "x"
    y <- o .: "y"
    either (fail . T.unpack) pure (mkNormalizedPoint x y)

-- | Logical slide-canvas coordinate (e.g. in @1024x576@ space).
data CanvasPoint = CanvasPoint
  { x :: !Double
  , y :: !Double
  }
  deriving stock (Show, Eq, Ord, Generic)

instance ToJSON CanvasPoint where
  toJSON p = Aeson.object ["x" .= p.x, "y" .= p.y]

instance FromJSON CanvasPoint where
  parseJSON = withObject "CanvasPoint" $ \o ->
    CanvasPoint <$> o .: "x" <*> o .: "y"

data InkTool
  = InkPen
  | InkHighlighter
  | InkEraser
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON InkTool where
  toJSON = \case
    InkPen -> Aeson.String "pen"
    InkHighlighter -> Aeson.String "highlighter"
    InkEraser -> Aeson.String "eraser"

instance FromJSON InkTool where
  parseJSON = withText "InkTool" $ \case
    "pen" -> pure InkPen
    "highlighter" -> pure InkHighlighter
    "eraser" -> pure InkEraser
    other -> fail ("Unknown InkTool: " <> T.unpack other)

data InkStroke = InkStroke
  { strokeId :: !Text
  , slide :: !SlideIndex
  , tool :: !InkTool
  , color :: !Text
  , width :: !Double
  , points :: ![CanvasPoint]
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON InkStroke where
  toJSON s =
    Aeson.object
      [ "id" .= s.strokeId
      , "slide" .= s.slide
      , "tool" .= s.tool
      , "color" .= s.color
      , "width" .= s.width
      , "points" .= s.points
      ]

instance FromJSON InkStroke where
  parseJSON = withObject "InkStroke" $ \o ->
    InkStroke
      <$> o .: "id"
      <*> o .: "slide"
      <*> o .: "tool"
      <*> o .: "color"
      <*> o .: "width"
      <*> o .: "points"

data SyncNavPayload = SyncNavPayload
  { slide :: !SlideIndex
  , click :: !ClickIndex
  , direction :: !StepDirection
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON SyncNavPayload where
  toJSON p =
    Aeson.object
      [ "slide" .= p.slide
      , "click" .= p.click
      , "direction" .= p.direction
      ]

instance FromJSON SyncNavPayload where
  parseJSON = withObject "SyncNavPayload" $ \o ->
    SyncNavPayload
      <$> o .: "slide"
      <*> o .: "click"
      <*> o .: "direction"

data LaserMovePayload = LaserMovePayload
  { active :: !Bool
  , position :: !NormalizedPoint
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON LaserMovePayload where
  toJSON p =
    Aeson.object
      [ "active" .= p.active
      , "position" .= p.position
      ]

instance FromJSON LaserMovePayload where
  parseJSON = withObject "LaserMovePayload" $ \o ->
    LaserMovePayload
      <$> o .: "active"
      <*> o .: "position"

data TimerPayload = TimerPayload
  { running :: !Bool
  , elapsedSec :: !Int
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON TimerPayload where
  toJSON p =
    Aeson.object
      [ "running" .= p.running
      , "elapsedSec" .= p.elapsedSec
      ]

instance FromJSON TimerPayload where
  parseJSON = withObject "TimerPayload" $ \o ->
    TimerPayload
      <$> o .: "running"
      <*> o .: "elapsedSec"

data SyncMessage
  = MsgHello !ClientRole
  | MsgSyncNav !SyncNavPayload
  | MsgLaserMove !LaserMovePayload
  | MsgInkStroke !InkStroke
  | MsgInkUndo !SlideIndex
  | MsgInkClear !SlideIndex
  | MsgPresenterTimer !TimerPayload
  | MsgReloadDeck !Text
  | MsgHotCss !Text
  | MsgHotDeck !Text
  | MsgDevError !Text
  | MsgDevClearError
  deriving stock (Show, Eq, Generic)

instance ToJSON SyncMessage where
  toJSON = \case
    MsgHello role -> Aeson.object ["type" .= ("hello" :: Text), "role" .= role]
    MsgSyncNav p ->
      Aeson.object ["type" .= ("sync_nav" :: Text), "payload" .= p]
    MsgLaserMove p ->
      Aeson.object ["type" .= ("laser_move" :: Text), "payload" .= p]
    MsgInkStroke s ->
      Aeson.object ["type" .= ("ink_stroke" :: Text), "stroke" .= s]
    MsgInkUndo idx ->
      Aeson.object ["type" .= ("ink_undo" :: Text), "slide" .= idx]
    MsgInkClear idx ->
      Aeson.object ["type" .= ("ink_clear" :: Text), "slide" .= idx]
    MsgPresenterTimer p ->
      Aeson.object ["type" .= ("presenter_timer" :: Text), "payload" .= p]
    MsgReloadDeck rev ->
      Aeson.object ["type" .= ("reload_deck" :: Text), "revision" .= rev]
    MsgHotCss rev ->
      Aeson.object ["type" .= ("hot_css" :: Text), "revision" .= rev]
    MsgHotDeck rev ->
      Aeson.object ["type" .= ("hot_deck" :: Text), "revision" .= rev]
    MsgDevError msg ->
      Aeson.object ["type" .= ("dev_error" :: Text), "message" .= msg]
    MsgDevClearError ->
      Aeson.object ["type" .= ("dev_clear_error" :: Text)]

instance FromJSON SyncMessage where
  parseJSON = withObject "SyncMessage" $ \o -> do
    ty :: Text <- o .: "type"
    case ty of
      "hello" -> MsgHello <$> o .: "role"
      "sync_nav" -> MsgSyncNav <$> o .: "payload"
      "laser_move" -> MsgLaserMove <$> o .: "payload"
      "ink_stroke" -> MsgInkStroke <$> o .: "stroke"
      "ink_undo" -> MsgInkUndo <$> o .: "slide"
      "ink_clear" -> MsgInkClear <$> o .: "slide"
      "presenter_timer" -> MsgPresenterTimer <$> o .: "payload"
      "reload_deck" -> MsgReloadDeck <$> o .: "revision"
      "hot_css" -> MsgHotCss <$> o .: "revision"
      "hot_deck" -> MsgHotDeck <$> o .: "revision"
      "dev_error" -> MsgDevError <$> o .: "message"
      "dev_clear_error" -> pure MsgDevClearError
      other -> fail ("Unknown SyncMessage type: " <> T.unpack other)

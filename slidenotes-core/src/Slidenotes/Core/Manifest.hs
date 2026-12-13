{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Slidenotes.Core.Manifest
  ( currentManifestSchemaVersion
  , SlideMeta (..)
  , DeckManifest (..)
  )
where

import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , withObject
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson qualified as Aeson
import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Slidenotes.Core.Types (DeckConfig, SlideIndex, SlideTransition)

currentManifestSchemaVersion :: Int
currentManifestSchemaVersion = 1

data SlideMeta = SlideMeta
  { index :: !SlideIndex
  , title :: !(Maybe Text)
  , layout :: !Text
  , transition :: !(Maybe SlideTransition)
  , transitionOut :: !(Maybe SlideTransition)
  , clicksTotal :: !Int
  , classes :: ![Text]
  , hasNotes :: !Bool
  , widgets :: ![Text]
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON SlideMeta where
  toJSON sm =
    Aeson.object
      [ "index" .= sm.index
      , "title" .= sm.title
      , "layout" .= sm.layout
      , "transition" .= sm.transition
      , "transitionOut" .= sm.transitionOut
      , "clicksTotal" .= sm.clicksTotal
      , "classes" .= sm.classes
      , "hasNotes" .= sm.hasNotes
      , "widgets" .= sm.widgets
      ]

instance FromJSON SlideMeta where
  parseJSON = withObject "SlideMeta" $ \o ->
    SlideMeta
      <$> o .: "index"
      <*> o .:? "title"
      <*> o .:? "layout" Aeson..!= "default"
      <*> o .:? "transition"
      <*> o .:? "transitionOut"
      <*> o .:? "clicksTotal" Aeson..!= 0
      <*> o .:? "classes" Aeson..!= []
      <*> o .:? "hasNotes" Aeson..!= False
      <*> o .:? "widgets" Aeson..!= []

-- | Thin runtime manifest embedded into prerendered static HTML.
-- Slide prose and code live in static HTML @\<template\>@ elements rather than
-- inside this manifest.
data DeckManifest = DeckManifest
  { schemaVersion :: !Int
  , config :: !DeckConfig
  , slides :: ![SlideMeta]
  , macros :: !(Map Text Text)
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON DeckManifest where
  toJSON dm =
    Aeson.object
      [ "schemaVersion" .= dm.schemaVersion
      , "config" .= dm.config
      , "slides" .= dm.slides
      , "macros" .= dm.macros
      ]

instance FromJSON DeckManifest where
  parseJSON = withObject "DeckManifest" $ \o ->
    DeckManifest
      <$> o .:? "schemaVersion" Aeson..!= currentManifestSchemaVersion
      <*> o .: "config"
      <*> o .: "slides"
      <*> o .:? "macros" Aeson..!= mempty

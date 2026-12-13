{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Compiler-internal typed slide IR.
-- This module is strictly internal to @slidenotes-compiler@ and is lowered
-- directly to prerendered static HTML + 'Slidenotes.Core.Manifest.DeckManifest'
-- at build time.
module Slidenotes.Compiler.Internal.IR
  ( DiagSeverity (..)
  , CompileDiagnostic (..)
  , SourceDep (..)
  , SlideFrontmatter (..)
  , emptySlideFrontmatter
  , CompiledSlide (..)
  , CompiledDeck (..)
  )
where

import Data.Map.Strict (Map)
import Data.Text (Text)
import GHC.Generics (Generic)

import Slidenotes.Core.Manifest (DeckManifest, SlideMeta)
import Slidenotes.Core.Types (BuildAnim, ListDepth, SlideTransition)

data DiagSeverity
  = DiagWarning
  | DiagError
  deriving stock (Show, Eq, Ord, Enum, Bounded, Generic)

data CompileDiagnostic = CompileDiagnostic
  { severity :: !DiagSeverity
  , slide :: !(Maybe Int)
  , message :: !Text
  }
  deriving stock (Show, Eq, Generic)

-- | External file tracked as a build dependency (e.g. for Shake @need@).
newtype SourceDep = SourceDep{path :: FilePath}
  deriving stock (Show, Eq, Ord, Generic)

data SlideFrontmatter = SlideFrontmatter
  { title :: !(Maybe Text)
  , layout :: !(Maybe Text)
  , transition :: !(Maybe SlideTransition)
  , transitionOut :: !(Maybe SlideTransition)
  , classes :: ![Text]
  , clicks :: !(Maybe Int)
  , incremental :: !(Maybe Bool)
  , incrementalDepth :: !(Maybe ListDepth)
  , listAnimation :: !(Maybe BuildAnim)
  , background :: !(Maybe Text)
  }
  deriving stock (Show, Eq, Generic)

emptySlideFrontmatter :: SlideFrontmatter
emptySlideFrontmatter =
  SlideFrontmatter
    { title = Nothing
    , layout = Nothing
    , transition = Nothing
    , transitionOut = Nothing
    , classes = []
    , clicks = Nothing
    , incremental = Nothing
    , incrementalDepth = Nothing
    , listAnimation = Nothing
    , background = Nothing
    }

data CompiledSlide = CompiledSlide
  { meta :: !SlideMeta
  , bodyHtml :: !Text
  , notesHtml :: !(Maybe Text)
  , scopedCss :: ![Text]
  , background :: !(Maybe Text)
  }
  deriving stock (Show, Eq, Generic)

data CompiledDeck = CompiledDeck
  { manifest :: !DeckManifest
  , slides :: ![CompiledSlide]
  , highlightCss :: !Text
  , extraCss :: ![Text]
  , fragments :: !(Map Text Text)
  , diagnostics :: ![CompileDiagnostic]
  , sourceDeps :: ![SourceDep]
  }
  deriving stock (Show, Eq, Generic)

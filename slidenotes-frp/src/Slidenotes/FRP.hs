-- | Top-level module for @slidenotes-frp@: Dunai FRP @StepCanvas@ combinators,
-- easing curves, declarative vector scenes, and built-in presentation widgets.
module Slidenotes.FRP
  ( module Slidenotes.FRP.Types
  , module Slidenotes.FRP.Easing
  , module Slidenotes.FRP.StepCanvas
  , module Slidenotes.FRP.Scene
  , module Slidenotes.FRP.CDCL
  , module Slidenotes.FRP.Widgets
  )
where

import Slidenotes.FRP.CDCL
import Slidenotes.FRP.Easing
import Slidenotes.FRP.Scene
import Slidenotes.FRP.StepCanvas
import Slidenotes.FRP.Types
import Slidenotes.FRP.Widgets

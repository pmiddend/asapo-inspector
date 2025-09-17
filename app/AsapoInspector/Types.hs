{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TemplateHaskell #-}

module AsapoInspector.Types
  ( BrickResourceName (InspectorResourceStreamList),
    AppState (..),
    _StreamSelect,
    StreamSelectData (..),
    streamSelectListWidget,
    streamSelectOriginalStreams,
    streamSelectLogMessage,
  )
where

import Asapo.Consumer (StreamInfo)
import Brick.Widgets.List (GenericList)
import Data.Text (Text)
import Data.Vector qualified as V
import Lens.Micro.Pro.TH (makePrisms)
import Lens.Micro.TH (makeLenses)

data BrickResourceName = InspectorResourceStreamList deriving (Eq, Ord, Show)

data StreamSelectData = StreamSelectData
  { _streamSelectListWidget :: GenericList BrickResourceName V.Vector StreamInfo,
    _streamSelectOriginalStreams :: [StreamInfo],
    _streamSelectLogMessage :: Text
  }

makeLenses ''StreamSelectData

data AppState
  = StreamSelect StreamSelectData
  | OtherState

makePrisms ''AppState

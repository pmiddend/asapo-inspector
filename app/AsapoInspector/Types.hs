{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE TemplateHaskell #-}

module AsapoInspector.Types
  ( BrickResourceName (InspectorResourceStreamList),
    AppState (..),
    _StreamSelect,
    StreamSelectData (..),
    streamSelectListWidget,
    streamSelectLogMessage,
  )
where

import Asapo.Consumer (MessageMeta, StreamInfo)
import Brick.Widgets.List (GenericList)
import Data.Text (Text)
import Data.Vector qualified as V
import Lens.Micro.Pro.TH (makePrisms)
import Lens.Micro.TH (makeLenses)

data BrickResourceName = InspectorResourceStreamList deriving (Eq, Ord, Show)

data StreamSelectData = StreamSelectData
  { _streamSelectListWidget :: GenericList BrickResourceName V.Vector StreamInfo,
    _streamSelectLogMessage :: Text
  }

makeLenses ''StreamSelectData

-- data MsgSelectData = MsgSelectData
--   { _msgSelectListWidget :: GenericList BrickResourceName V.Vector MessageMeta,
--     _msgSelectOriginalMsgs :: [MessageMeta],
--     _msgSelectLogMessage :: Text
--   }

-- makeLenses ''MsgSelectData

data AppState
  = StreamSelect StreamSelectData
  | OtherState

makePrisms ''AppState

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}

module AsapoInspector.Types
  ( BrickResourceName (..),
    AppState (..),
    _StreamSelect,
    _MsgSelect,
    StreamSelectData (..),
    streamSelectListWidget,
    streamSelectLogMessage,
    MsgSelectData (..),
    msgSelectListWidget,
    msgSelectLogMessage,
  )
where

import Asapo.Consumer (MessageMeta, StreamInfo)
import Brick.Widgets.List (GenericList)
import Data.Text (Text)
import Data.Vector qualified as V
import Lens.Micro (Lens', lens)
import Lens.Micro.Pro (Prism', prism')

data BrickResourceName
  = InspectorResourceStreamList
  | InspectorResourceMsgList
  deriving (Eq, Ord, Show)

data StreamSelectData = StreamSelectData
  { _streamSelectListWidget :: GenericList BrickResourceName V.Vector StreamInfo,
    _streamSelectLogMessage :: Text
  }

streamSelectListWidget :: Lens' StreamSelectData (GenericList BrickResourceName V.Vector StreamInfo)
streamSelectListWidget = lens _streamSelectListWidget (\s v -> StreamSelectData v (_streamSelectLogMessage s))

streamSelectLogMessage :: Lens' StreamSelectData Text
streamSelectLogMessage = lens _streamSelectLogMessage (\s v -> StreamSelectData (_streamSelectListWidget s) v)

data MsgSelectData = MsgSelectData
  { _msgSelectListWidget :: GenericList BrickResourceName V.Vector MessageMeta,
    _msgSelectLogMessage :: Text
  }

msgSelectListWidget :: Lens' MsgSelectData (GenericList BrickResourceName V.Vector MessageMeta)
msgSelectListWidget = lens _msgSelectListWidget (\s v -> MsgSelectData v (_msgSelectLogMessage s))

msgSelectLogMessage :: Lens' MsgSelectData Text
msgSelectLogMessage = lens _msgSelectLogMessage (\s v -> MsgSelectData (_msgSelectListWidget s) v)

data AppState
  = StreamSelect StreamSelectData
  | MsgSelect MsgSelectData

_StreamSelect :: Prism' AppState StreamSelectData
_StreamSelect =
  prism'
    StreamSelect
    (\case StreamSelect sub -> Just sub; _ -> Nothing)

_MsgSelect :: Prism' AppState MsgSelectData
_MsgSelect =
  prism'
    MsgSelect
    (\case MsgSelect sub -> Just sub; _ -> Nothing)

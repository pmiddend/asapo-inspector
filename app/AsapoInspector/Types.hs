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
    msgSelectPreviousStream,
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
streamSelectListWidget = lens _streamSelectListWidget (\s v -> s {_streamSelectListWidget = v})

streamSelectLogMessage :: Lens' StreamSelectData Text
streamSelectLogMessage = lens _streamSelectLogMessage (\s v -> s {_streamSelectLogMessage = v})

data MsgSelectData = MsgSelectData
  { _msgSelectListWidget :: GenericList BrickResourceName V.Vector MessageMeta,
    _msgSelectLogMessage :: Text,
    _msgSelectPreviousStream :: StreamSelectData
  }

msgSelectListWidget :: Lens' MsgSelectData (GenericList BrickResourceName V.Vector MessageMeta)
msgSelectListWidget = lens _msgSelectListWidget (\s v -> s {_msgSelectListWidget = v})

msgSelectLogMessage :: Lens' MsgSelectData Text
msgSelectLogMessage = lens _msgSelectLogMessage (\s v -> s {_msgSelectLogMessage = v})

msgSelectPreviousStream :: Lens' MsgSelectData StreamSelectData
msgSelectPreviousStream = lens _msgSelectPreviousStream (\s v -> s {_msgSelectPreviousStream = v})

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

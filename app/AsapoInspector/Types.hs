{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# HLINT ignore "Use newtype instead of data" #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module AsapoInspector.Types
  ( InspectorResourceName (..),
    AppState (..),
    _StreamSelect,
    _MsgSelect,
    StreamSelectData (..),
    streamSelectListWidget,
    streamSelectLogMessage,
    streamSelectConsumer,
    streamSelectLoginData,
    MsgSelectData (..),
    msgSelectListWidget,
    msgSelectLogMessage,
    msgSelectPreviousStream,
    msgSelectConsumer,
    msgSelectSelected,
    msgSelectStreamName,
    LoginData (..),
    LoginFormData (..),
    loginForm,
    loginServer,
    loginBeamtime,
    loginDataSource,
    loginInstanceId,
    loginPipelineStep,
    loginBeamline,
    SizedStreamInfo (..),
    siLastId,
    siName,
    siFinished,
    siNextStream,
    siCreated,
    siLastEntry,
    siSize,
    _Login,
    InspectorEvent,
    ColumnWidths (ColumnWidths),
    StreamListWidget,
    streamListUnderlying,
  )
where

import Asapo.Consumer (Consumer, MessageMeta)
import Asapo.Either.Common (MessageId, StreamName)
import Brick.Forms (Form)
import Brick.Widgets.List (GenericList)
import Brick.Widgets.TabularList.Mixed (ColWidth, MixedTabularList (MixedTabularList, list))
import Data.ByteString qualified as BS
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Vector qualified as V
import Lens.Micro (Lens', lens)
import Lens.Micro.Pro (Prism', prism')

type InspectorEvent = ()

data SizedStreamInfo = SizedStreamInfo
  { _siLastId :: !MessageId,
    _siName :: !StreamName,
    _siFinished :: !Bool,
    _siNextStream :: !Text,
    _siCreated :: !UTCTime,
    _siLastEntry :: !UTCTime,
    _siSize :: !Int
  }
  deriving (Show)

siLastId :: Lens' SizedStreamInfo MessageId
siLastId = lens _siLastId (\s v -> s {_siLastId = v})

siName :: Lens' SizedStreamInfo StreamName
siName = lens _siName (\s v -> s {_siName = v})

siFinished :: Lens' SizedStreamInfo Bool
siFinished = lens _siFinished (\s v -> s {_siFinished = v})

siNextStream :: Lens' SizedStreamInfo Text
siNextStream = lens _siNextStream (\s v -> s {_siNextStream = v})

siCreated :: Lens' SizedStreamInfo UTCTime
siCreated = lens _siCreated (\s v -> s {_siCreated = v})

siLastEntry :: Lens' SizedStreamInfo UTCTime
siLastEntry = lens _siLastEntry (\s v -> s {_siLastEntry = v})

siSize :: Lens' SizedStreamInfo Int
siSize = lens _siSize (\s v -> s {_siSize = v})

data InspectorResourceName
  = InspectorResourceStreamList
  | InspectorResourceMsgList
  | InspectorLoginName
  | InspectorLoginBeamtime
  | InspectorLoginDataSource
  | InspectorViewViewport
  deriving (Eq, Ord, Show)

newtype ColumnWidths = ColumnWidths [ColWidth]

type StreamListWidget = MixedTabularList InspectorResourceName SizedStreamInfo ColumnWidths

data StreamSelectData = StreamSelectData
  { _streamSelectListWidget :: StreamListWidget,
    _streamSelectLogMessage :: Text,
    _streamSelectConsumer :: Consumer,
    _streamSelectLoginFormData :: LoginFormData
  }

streamSelectListWidget :: Lens' StreamSelectData StreamListWidget
streamSelectListWidget = lens _streamSelectListWidget (\s v -> s {_streamSelectListWidget = v})

streamListUnderlying :: Lens' StreamListWidget (GenericList InspectorResourceName Seq.Seq SizedStreamInfo)
streamListUnderlying = lens getter setter
  where
    getter MixedTabularList {list} = list
    setter s newList = s {list = newList}

streamSelectLogMessage :: Lens' StreamSelectData Text
streamSelectLogMessage = lens _streamSelectLogMessage (\s v -> s {_streamSelectLogMessage = v})

streamSelectConsumer :: Lens' StreamSelectData Consumer
streamSelectConsumer = lens _streamSelectConsumer (\s v -> s {_streamSelectConsumer = v})

streamSelectLoginData :: Lens' StreamSelectData LoginFormData
streamSelectLoginData = lens _streamSelectLoginFormData (\s v -> s {_streamSelectLoginFormData = v})

data MsgSelectData = MsgSelectData
  { _msgSelectListWidget :: GenericList InspectorResourceName V.Vector MessageMeta,
    _msgSelectLogMessage :: Text,
    _msgSelectPreviousStream :: StreamSelectData,
    _msgSelectConsumer :: Consumer,
    _msgSelectSelected :: Maybe (MessageMeta, BS.ByteString),
    _msgSelectStreamName :: StreamName
  }

msgSelectListWidget :: Lens' MsgSelectData (GenericList InspectorResourceName V.Vector MessageMeta)
msgSelectListWidget = lens _msgSelectListWidget (\s v -> s {_msgSelectListWidget = v})

msgSelectLogMessage :: Lens' MsgSelectData Text
msgSelectLogMessage = lens _msgSelectLogMessage (\s v -> s {_msgSelectLogMessage = v})

msgSelectPreviousStream :: Lens' MsgSelectData StreamSelectData
msgSelectPreviousStream = lens _msgSelectPreviousStream (\s v -> s {_msgSelectPreviousStream = v})

msgSelectConsumer :: Lens' MsgSelectData Consumer
msgSelectConsumer = lens _msgSelectConsumer (\s v -> s {_msgSelectConsumer = v})

msgSelectSelected :: Lens' MsgSelectData (Maybe (MessageMeta, BS.ByteString))
msgSelectSelected = lens _msgSelectSelected (\s v -> s {_msgSelectSelected = v})

msgSelectStreamName :: Lens' MsgSelectData StreamName
msgSelectStreamName = lens _msgSelectStreamName (\s v -> s {_msgSelectStreamName = v})

data LoginFormData = LoginFormData
  { _loginServer :: Text,
    _loginBeamtime :: Text,
    _loginInstanceId :: Text,
    _loginPipelineStep :: Text,
    _loginBeamline :: Text,
    _loginDataSource :: Text
  }
  deriving (Show)

loginServer :: Lens' LoginFormData Text
loginServer = lens _loginServer (\s v -> s {_loginServer = v})

loginBeamtime :: Lens' LoginFormData Text
loginBeamtime = lens _loginBeamtime (\s v -> s {_loginBeamtime = v})

loginDataSource :: Lens' LoginFormData Text
loginDataSource = lens _loginDataSource (\s v -> s {_loginDataSource = v})

loginInstanceId :: Lens' LoginFormData Text
loginInstanceId = lens _loginInstanceId (\s v -> s {_loginInstanceId = v})

loginPipelineStep :: Lens' LoginFormData Text
loginPipelineStep = lens _loginPipelineStep (\s v -> s {_loginPipelineStep = v})

loginBeamline :: Lens' LoginFormData Text
loginBeamline = lens _loginBeamline (\s v -> s {_loginBeamline = v})

data LoginData = LoginData {_loginForm :: Form LoginFormData InspectorEvent InspectorResourceName}

loginForm :: Lens' LoginData (Form LoginFormData InspectorEvent InspectorResourceName)
loginForm = lens _loginForm (\s v -> s {_loginForm = v})

data AppState
  = StreamSelect StreamSelectData
  | MsgSelect MsgSelectData
  | Login LoginData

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

_Login :: Prism' AppState LoginData
_Login =
  prism'
    Login
    (\case Login sub -> Just sub; _ -> Nothing)

{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# HLINT ignore "Use newtype instead of data" #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module AsapoInspector.Types
  ( InspectorResourceName (..),
    AppState (..),
    _StreamSelectL,
    _MsgSelectL,
    InspectorEditor,
    StreamSelectData (..),
    streamSelectListWidgetL,
    streamSelectLogMessageL,
    streamSelectConsumerL,
    streamSelectLoginDataL,
    MsgListWidget,
    msgListUnderlyingL,
    MsgSelectData (..),
    msgSelectListWidgetL,
    msgSelectLogMessageL,
    msgSelectPreviousStreamL,
    msgSelectConsumerL,
    msgSelectSelectedL,
    msgSelectStreamNameL,
    msgSelectProgramInputL,
    LoginData (..),
    LoginFormData (..),
    loginFormL,
    loginServerL,
    loginBeamtimeL,
    loginDataSourceL,
    loginInstanceIdL,
    loginPipelineStepL,
    loginBeamlineL,
    SizedStreamInfo (..),
    siLastIdL,
    siNameL,
    siFinishedL,
    siNextStreamL,
    siCreatedL,
    siLastEntryL,
    siSizeL,
    _LoginL,
    InspectorEvent,
    ColumnWidths (ColumnWidths),
    StreamListWidget,
    streamListUnderlyingL,
  )
where

import Asapo.Consumer (Consumer, MessageMeta)
import Asapo.Either.Common (MessageId, StreamName)
import Brick.Forms (Form)
import Brick.Widgets.Edit (Editor)
import Brick.Widgets.List (GenericList)
import Brick.Widgets.TabularList.Mixed (ColWidth, MixedTabularList (MixedTabularList, list))
import Data.ByteString qualified as BS
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Time (UTCTime)
import Lens.Micro (Lens', lens)
import Lens.Micro.Pro (Prism', prism')

type InspectorEvent = ()

data SizedStreamInfo = SizedStreamInfo
  { siLastId :: !MessageId,
    siName :: !StreamName,
    siFinished :: !Bool,
    siNextStream :: !Text,
    siCreated :: !UTCTime,
    siLastEntry :: !UTCTime,
    siSize :: !Int
  }
  deriving (Show)

siLastIdL :: Lens' SizedStreamInfo MessageId
siLastIdL = lens siLastId (\s v -> s {siLastId = v})

siNameL :: Lens' SizedStreamInfo StreamName
siNameL = lens siName (\s v -> s {siName = v})

siFinishedL :: Lens' SizedStreamInfo Bool
siFinishedL = lens siFinished (\s v -> s {siFinished = v})

siNextStreamL :: Lens' SizedStreamInfo Text
siNextStreamL = lens siNextStream (\s v -> s {siNextStream = v})

siCreatedL :: Lens' SizedStreamInfo UTCTime
siCreatedL = lens siCreated (\s v -> s {siCreated = v})

siLastEntryL :: Lens' SizedStreamInfo UTCTime
siLastEntryL = lens siLastEntry (\s v -> s {siLastEntry = v})

siSizeL :: Lens' SizedStreamInfo Int
siSizeL = lens siSize (\s v -> s {siSize = v})

data InspectorResourceName
  = InspectorResourceStreamList
  | InspectorResourceMsgList
  | InspectorLoginName
  | InspectorLoginBeamtime
  | InspectorLoginDataSource
  | InspectorViewViewport
  | InspectorOpenInProgramEdit
  deriving (Eq, Ord, Show)

newtype ColumnWidths = ColumnWidths [ColWidth]

type StreamListWidget = MixedTabularList InspectorResourceName SizedStreamInfo ColumnWidths

data StreamSelectData = StreamSelectData
  { streamSelectListWidget :: StreamListWidget,
    streamSelectLogMessage :: Text,
    streamSelectConsumer :: Consumer,
    streamSelectLoginFormData :: LoginFormData
  }

streamSelectListWidgetL :: Lens' StreamSelectData StreamListWidget
streamSelectListWidgetL = lens streamSelectListWidget (\s v -> s {streamSelectListWidget = v})

streamListUnderlyingL :: Lens' StreamListWidget (GenericList InspectorResourceName Seq.Seq SizedStreamInfo)
streamListUnderlyingL = lens getter setter
  where
    getter MixedTabularList {list} = list
    setter s newList = s {list = newList}

streamSelectLogMessageL :: Lens' StreamSelectData Text
streamSelectLogMessageL = lens streamSelectLogMessage (\s v -> s {streamSelectLogMessage = v})

streamSelectConsumerL :: Lens' StreamSelectData Consumer
streamSelectConsumerL = lens streamSelectConsumer (\s v -> s {streamSelectConsumer = v})

streamSelectLoginDataL :: Lens' StreamSelectData LoginFormData
streamSelectLoginDataL = lens streamSelectLoginFormData (\s v -> s {streamSelectLoginFormData = v})

type InspectorEditor = Editor Text InspectorResourceName

type MsgListWidget = MixedTabularList InspectorResourceName MessageMeta ColumnWidths

data MsgSelectData = MsgSelectData
  { msgSelectListWidget :: MsgListWidget,
    msgSelectLogMessage :: Text,
    msgSelectPreviousStream :: StreamSelectData,
    msgSelectConsumer :: Consumer,
    msgSelectSelected :: Maybe (MessageMeta, BS.ByteString),
    msgSelectStreamName :: StreamName,
    msgSelectProgramInput :: Maybe InspectorEditor
  }

msgSelectListWidgetL :: Lens' MsgSelectData MsgListWidget
msgSelectListWidgetL = lens msgSelectListWidget (\s v -> s {msgSelectListWidget = v})

msgListUnderlyingL :: Lens' MsgListWidget (GenericList InspectorResourceName Seq.Seq MessageMeta)
msgListUnderlyingL = lens getter setter
  where
    getter MixedTabularList {list} = list
    setter s newList = s {list = newList}

msgSelectLogMessageL :: Lens' MsgSelectData Text
msgSelectLogMessageL = lens msgSelectLogMessage (\s v -> s {msgSelectLogMessage = v})

msgSelectPreviousStreamL :: Lens' MsgSelectData StreamSelectData
msgSelectPreviousStreamL = lens msgSelectPreviousStream (\s v -> s {msgSelectPreviousStream = v})

msgSelectConsumerL :: Lens' MsgSelectData Consumer
msgSelectConsumerL = lens msgSelectConsumer (\s v -> s {msgSelectConsumer = v})

msgSelectSelectedL :: Lens' MsgSelectData (Maybe (MessageMeta, BS.ByteString))
msgSelectSelectedL = lens msgSelectSelected (\s v -> s {msgSelectSelected = v})

msgSelectStreamNameL :: Lens' MsgSelectData StreamName
msgSelectStreamNameL = lens msgSelectStreamName (\s v -> s {msgSelectStreamName = v})

msgSelectProgramInputL :: Lens' MsgSelectData (Maybe InspectorEditor)
msgSelectProgramInputL = lens msgSelectProgramInput (\s v -> s {msgSelectProgramInput = v})

data LoginFormData = LoginFormData
  { loginServer :: Text,
    loginBeamtime :: Text,
    loginInstanceId :: Text,
    loginPipelineStep :: Text,
    loginBeamline :: Text,
    loginDataSource :: Text
  }
  deriving (Show)

loginServerL :: Lens' LoginFormData Text
loginServerL = lens loginServer (\s v -> s {loginServer = v})

loginBeamtimeL :: Lens' LoginFormData Text
loginBeamtimeL = lens loginBeamtime (\s v -> s {loginBeamtime = v})

loginDataSourceL :: Lens' LoginFormData Text
loginDataSourceL = lens loginDataSource (\s v -> s {loginDataSource = v})

loginInstanceIdL :: Lens' LoginFormData Text
loginInstanceIdL = lens loginInstanceId (\s v -> s {loginInstanceId = v})

loginPipelineStepL :: Lens' LoginFormData Text
loginPipelineStepL = lens loginPipelineStep (\s v -> s {loginPipelineStep = v})

loginBeamlineL :: Lens' LoginFormData Text
loginBeamlineL = lens loginBeamline (\s v -> s {loginBeamline = v})

data LoginData = LoginData {loginForm :: Form LoginFormData InspectorEvent InspectorResourceName}

loginFormL :: Lens' LoginData (Form LoginFormData InspectorEvent InspectorResourceName)
loginFormL = lens loginForm (\s v -> s {loginForm = v})

data AppState
  = StreamSelect StreamSelectData
  | MsgSelect MsgSelectData
  | Login LoginData

_StreamSelectL :: Prism' AppState StreamSelectData
_StreamSelectL =
  prism'
    StreamSelect
    (\case StreamSelect sub -> Just sub; _ -> Nothing)

_MsgSelectL :: Prism' AppState MsgSelectData
_MsgSelectL =
  prism'
    MsgSelect
    (\case MsgSelect sub -> Just sub; _ -> Nothing)

_LoginL :: Prism' AppState LoginData
_LoginL =
  prism'
    Login
    (\case Login sub -> Just sub; _ -> Nothing)

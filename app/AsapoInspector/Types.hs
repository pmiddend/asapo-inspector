{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use newtype instead of data" #-}

module AsapoInspector.Types
  ( BrickResourceName (..),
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
    LoginData (..),
    LoginFormData (..),
    loginForm,
    loginServer,
    loginBeamtime,
    loginDataSource,
    loginInstanceId,
    loginPipelineStep,
    loginBeamline,
    _Login,
    InspectorEvent,
  )
where

import Asapo.Consumer (Consumer, MessageMeta, StreamInfo)
import Brick.Forms (Form)
import Brick.Widgets.List (GenericList)
import Data.Text (Text)
import Data.Vector qualified as V
import Lens.Micro (Lens', lens)
import Lens.Micro.Pro (Prism', prism')

type InspectorEvent = ()

data BrickResourceName
  = InspectorResourceStreamList
  | InspectorResourceMsgList
  | InspectorLoginName
  | InspectorLoginBeamtime
  | InspectorLoginDataSource
  deriving (Eq, Ord, Show)

data StreamSelectData = StreamSelectData
  { _streamSelectListWidget :: GenericList BrickResourceName V.Vector StreamInfo,
    _streamSelectLogMessage :: Text,
    _streamSelectConsumer :: Consumer,
    _streamSelectLoginFormData :: LoginFormData
  }

streamSelectListWidget :: Lens' StreamSelectData (GenericList BrickResourceName V.Vector StreamInfo)
streamSelectListWidget = lens _streamSelectListWidget (\s v -> s {_streamSelectListWidget = v})

streamSelectLogMessage :: Lens' StreamSelectData Text
streamSelectLogMessage = lens _streamSelectLogMessage (\s v -> s {_streamSelectLogMessage = v})

streamSelectConsumer :: Lens' StreamSelectData Consumer
streamSelectConsumer = lens _streamSelectConsumer (\s v -> s {_streamSelectConsumer = v})

streamSelectLoginData :: Lens' StreamSelectData LoginFormData
streamSelectLoginData = lens _streamSelectLoginFormData (\s v -> s {_streamSelectLoginFormData = v})

data MsgSelectData = MsgSelectData
  { _msgSelectListWidget :: GenericList BrickResourceName V.Vector MessageMeta,
    _msgSelectLogMessage :: Text,
    _msgSelectPreviousStream :: StreamSelectData,
    _msgSelectConsumer :: Consumer
  }

msgSelectListWidget :: Lens' MsgSelectData (GenericList BrickResourceName V.Vector MessageMeta)
msgSelectListWidget = lens _msgSelectListWidget (\s v -> s {_msgSelectListWidget = v})

msgSelectLogMessage :: Lens' MsgSelectData Text
msgSelectLogMessage = lens _msgSelectLogMessage (\s v -> s {_msgSelectLogMessage = v})

msgSelectPreviousStream :: Lens' MsgSelectData StreamSelectData
msgSelectPreviousStream = lens _msgSelectPreviousStream (\s v -> s {_msgSelectPreviousStream = v})

msgSelectConsumer :: Lens' MsgSelectData Consumer
msgSelectConsumer = lens _msgSelectConsumer (\s v -> s {_msgSelectConsumer = v})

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

data LoginData = LoginData {_loginForm :: Form LoginFormData InspectorEvent BrickResourceName}

loginForm :: Lens' LoginData (Form LoginFormData InspectorEvent BrickResourceName)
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

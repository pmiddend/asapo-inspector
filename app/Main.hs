{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Move brackets to avoid $" #-}

module Main (main) where

import Asapo.Consumer (FilesystemFlag (WithoutFilesystem), MessageMeta (MessageMeta), ServerName (ServerName), SourcePath (SourcePath), StreamFilter (FilterAllStreams), createConsumer, freeConsumer, getStreamList, withGroupId)
import Asapo.Either.Consumer (MessageMeta (messageMetaId, messageMetaSize), getNextMessageMeta)
import Asapo.Producer
import AsapoInspector.Types
  ( AppState (Login, MsgSelect, StreamSelect),
    BrickResourceName (InspectorLoginBeamtime, InspectorLoginDataSource, InspectorLoginName, InspectorResourceMsgList, InspectorResourceStreamList),
    InspectorEvent,
    LoginData (LoginData),
    LoginFormData (LoginFormData, _loginBeamline, _loginBeamtime, _loginDataSource, _loginInstanceId, _loginPipelineStep, _loginServer),
    MsgSelectData (MsgSelectData, _msgSelectConsumer, _msgSelectListWidget, _msgSelectLogMessage, _msgSelectPreviousStream),
    StreamSelectData (StreamSelectData, _streamSelectConsumer, _streamSelectListWidget, _streamSelectLogMessage, _streamSelectLoginFormData),
    loginBeamline,
    loginBeamtime,
    loginDataSource,
    loginForm,
    loginInstanceId,
    loginPipelineStep,
    loginServer,
    msgSelectListWidget,
    msgSelectLogMessage,
    msgSelectPreviousStream,
    streamSelectConsumer,
    streamSelectListWidget,
    streamSelectLogMessage,
    streamSelectLoginData,
    _Login,
    _MsgSelect,
    _StreamSelect,
  )
import Brick (App (App, appAttrMap, appChooseCursor, appDraw, appHandleEvent, appStartEvent), AttrMap, AttrName, BrickEvent (VtyEvent), CursorLocation, EventM, Widget, attrName, get, halt, on, put)
import Brick.AttrMap (attrMap)
import Brick.Forms (Form, editTextField, formState, handleFormEvent, newForm, renderForm, (@@=))
import Brick.Main (defaultMain)
import Brick.Types (zoom)
import Brick.Util (bg)
import Brick.Widgets.Border (border)
import Brick.Widgets.Center (hCenter, vCenter)
import Brick.Widgets.Core as Widgets
import Brick.Widgets.Edit (editAttr, editFocusedAttr)
import Brick.Widgets.List (GenericList (listSelected), handleListEvent, list, listElements, listElementsL, listMoveTo, listSelectedElementL, renderList)
import Control.Applicative (pure, (<*>), (<|>))
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Loops (unfoldM)
import Data.Bool (Bool (True))
import Data.Either (Either (Left, Right))
import Data.Foldable (foldMap)
import Data.Function (($), (.))
import Data.Functor ((<$>))
import Data.Int (Int)
import Data.List (length, lookup)
import Data.Ord (min)
import Data.Semigroup (Semigroup ((<>)))
import Data.String (String)
import Data.Text (Text, null, pack)
import Data.Time (FormatTime, defaultTimeLocale, getCurrentTime)
import Data.Time.Format (formatTime)
import Data.Vector qualified as V
import Data.Version (showVersion)
import Graphics.Vty (Event (EvKey), Key (KChar, KEnter, KEsc), black, blue, brightBlue, white, withForeColor, yellow)
import Graphics.Vty.Attributes (defAttr)
import Lens.Micro (to, (^.), (^?))
import Lens.Micro.Pro ((.=))
import Network.BSD (getHostName)
import Options.Applicative qualified as Opt
import Paths_asapo_inspector (version)
import System.Environment (getEnvironment)
import System.IO (IO)
import Text.Show (Show (show))
import Prelude (Maybe (Just, Nothing))

-- data TestStructure = TestStructure
--   { _foo :: Int
--   }

-- makeLenses ''TestStructure

mkForm :: LoginFormData -> Form LoginFormData e BrickResourceName
mkForm =
  let label s w = padBottom (Pad 1) $ (vLimit 1 $ hLimit 15 $ str s <+> fill ' ') <+> w
   in newForm
        [ label "Server:" @@= editTextField loginServer InspectorLoginName (Just 1),
          label "Beamtime:" @@= editTextField loginBeamtime InspectorLoginBeamtime (Just 1),
          label "Datasource:" @@= editTextField loginDataSource InspectorLoginDataSource (Just 1)
        ]

data Options = Options
  { server :: Maybe ServerName,
    beamtime :: Maybe Beamtime,
    dataSource :: Maybe DataSource,
    token :: Token
  }

optionalOption :: (Opt.Alternative f) => f a -> f (Maybe a)
optionalOption x = pure Nothing <|> Just <$> x

optionsParser :: Maybe Text -> Opt.Parser Options
optionsParser tokenFromEnv =
  Options
    <$> optionalOption (ServerName <$> Opt.strOption (Opt.long "server" <> Opt.help "asapo server to connect to (usually something on port 8400)"))
    <*> optionalOption (Beamtime <$> Opt.strOption (Opt.long "beamtime" <> Opt.help "beamtime to look for streams"))
    <*> optionalOption (DataSource <$> Opt.strOption (Opt.long "data-source" <> Opt.help "data source to look for streams"))
    <*> (Token <$> Opt.strOption (Opt.long "token" <> Opt.help "asapo token to use for authentication (note: can also be specified via the ASAPO_INSPECTOR_TOKEN environment variable)" <> foldMap Opt.value tokenFromEnv))

main :: IO ()
main = do
  env <- getEnvironment
  let tokenFromEnv = pack <$> lookup "ASAPO_INSPECTOR_TOKEN" env
      opts =
        Opt.info
          (optionsParser tokenFromEnv Opt.<**> Opt.helper Opt.<**> Opt.simpleVersioner (showVersion version))
          ( Opt.fullDesc
              <> Opt.progDesc "Inspect data and streams of an asapo instance"
              <> Opt.header "asapo-inspector - inspect an asapo instance"
          )
  parsedOpts <- Opt.execParser opts
  realMain parsedOpts

type InspectorWidget = Widget BrickResourceName

inspectorAttrHeaderLine :: AttrName
inspectorAttrHeaderLine = attrName "header-line"

inspectorAttrFooterLine :: AttrName
inspectorAttrFooterLine = attrName "footer-line"

inspectorAttrFocusedListItem :: AttrName
inspectorAttrFocusedListItem = attrName "focused-list-item"

toText :: (Show a) => a -> Text
toText = pack . show

brickDraw :: AppState -> [InspectorWidget]
brickDraw (StreamSelect d) =
  let renderListItem :: Bool -> StreamInfo -> InspectorWidget
      renderListItem isSelected (StreamInfo {streamInfoName = StreamName streamName}) =
        if isSelected
          then withAttr inspectorAttrFocusedListItem (Widgets.txtWrap streamName)
          else Widgets.txt streamName
   in [ withAttr inspectorAttrHeaderLine (Widgets.txtWrap (toText (V.length (listElements (d ^. streamSelectListWidget))) <> " stream(s)"))
          <=> renderList renderListItem True (d ^. streamSelectListWidget)
          <=> (withAttr inspectorAttrFooterLine (Widgets.txtWrap "[ret] select | [r] reload list | [esc] back") <+> withAttr inspectorAttrFooterLine (Widgets.txtWrap (if null (d ^. streamSelectLogMessage) then "  " else d ^. streamSelectLogMessage)))
      ]
brickDraw (MsgSelect d) =
  let renderListItem :: Bool -> MessageMeta -> InspectorWidget
      renderListItem isSelected (MessageMeta {messageMetaId = MessageId messageId', messageMetaSize}) =
        let title = toText messageId' <> " (" <> toText messageMetaSize <> " bytes)"
         in if isSelected
              then withAttr inspectorAttrFocusedListItem (Widgets.txtWrap title)
              else Widgets.txt title
   in [ withAttr inspectorAttrHeaderLine (Widgets.txtWrap (toText (V.length (d ^. msgSelectListWidget . listElementsL)) <> " msg(s)"))
          <=> renderList renderListItem True (d ^. msgSelectListWidget)
          <=> ( withAttr inspectorAttrFooterLine (Widgets.txtWrap "[r] reload list | [esc] back")
                  <+> withAttr
                    inspectorAttrFooterLine
                    ( Widgets.txtWrap
                        ( if null (d ^. msgSelectLogMessage)
                            then "  "
                            else d ^. msgSelectLogMessage
                        )
                    )
              )
      ]
brickDraw (Login (LoginData formData)) =
  let headline = Widgets.padBottom (Pad 1) (Widgets.txt "Enter ASAP:O credentials.")
      footline = Widgets.padTop (Pad 1) (Widgets.txt "Press Enter to continue or Esc to exit.")
   in [vCenter $ hCenter $ hLimit 50 $ border $ headline <=> renderForm formData <=> footline]

brickChooseCursor :: AppState -> [CursorLocation BrickResourceName] -> Maybe (CursorLocation BrickResourceName)
brickChooseCursor _state _locations = Nothing

formatTime' :: (FormatTime t) => String -> t -> Text
formatTime' formatString timeValue = pack (formatTime defaultTimeLocale formatString timeValue)

brickHandleEventStreamList :: BrickEvent BrickResourceName e -> StreamSelectData -> EventM BrickResourceName AppState ()
brickHandleEventStreamList (VtyEvent (EvKey KEsc _)) streamSelectData = do
  liftIO (freeConsumer (streamSelectData ^. streamSelectConsumer))
  put
    ( Login
        ( LoginData
            ( mkForm (streamSelectData ^. streamSelectLoginData)
            )
        )
    )
brickHandleEventStreamList (VtyEvent (EvKey KEnter _)) streamSelectData =
  case streamSelectData ^? streamSelectListWidget . listSelectedElementL of
    Nothing -> pure ()
    Just selectedStream -> do
      let consumer = streamSelectData ^. streamSelectConsumer
      messages <- liftIO $ withGroupId consumer \groupId -> unfoldM $ do
        getNextResult <- getNextMessageMeta consumer (streamInfoName selectedStream) groupId
        case getNextResult of
          Left _ -> pure Nothing
          Right m -> pure (Just m)
      currentTime <- liftIO getCurrentTime

      put
        ( MsgSelect
            ( MsgSelectData
                { _msgSelectListWidget = list InspectorResourceMsgList (V.fromList messages) 1,
                  _msgSelectLogMessage = "[" <> formatTime' "%H:%M:%S" currentTime <> "] loaded",
                  _msgSelectPreviousStream = streamSelectData,
                  _msgSelectConsumer = consumer
                }
            )
        )
brickHandleEventStreamList (VtyEvent (EvKey (KChar 'r') _)) streamSelectData = do
  streams <- liftIO (getStreamList (streamSelectData ^. streamSelectConsumer) Nothing FilterAllStreams)
  currentTime <- liftIO getCurrentTime
  _StreamSelect . streamSelectLogMessage .= "[" <> formatTime' "%H:%M:%S" currentTime <> "] reloaded"
  let currentList = streamSelectData ^. streamSelectListWidget
      previousIndex :: Maybe Int
      previousIndex = listSelected currentList
      newIndex :: Maybe Int
      newIndex = min (length streams) <$> previousIndex
  _StreamSelect
    . streamSelectListWidget
    .= ( case newIndex of
           Nothing -> listWidgetFromStreams streams
           Just newIndex' -> newIndex' `listMoveTo` listWidgetFromStreams streams
       )
brickHandleEventStreamList (VtyEvent e) _streamSelectData = zoom (_StreamSelect . streamSelectListWidget) (handleListEvent e)
brickHandleEventStreamList _event _streamSelectData = pure ()

brickHandleEventMsgList :: BrickEvent BrickResourceName e -> MsgSelectData -> EventM BrickResourceName AppState ()
brickHandleEventMsgList (VtyEvent (EvKey KEsc _)) msgSelectData = put (StreamSelect (msgSelectData ^. msgSelectPreviousStream))
brickHandleEventMsgList (VtyEvent e) _msgSelectData = zoom (_MsgSelect . msgSelectListWidget) (handleListEvent e)
brickHandleEventMsgList _event _msgSelectData = pure ()

initializeStreamSelect :: (MonadIO m) => ServerName -> Beamtime -> DataSource -> InstanceId -> PipelineStep -> Beamline -> Token -> m AppState
initializeStreamSelect server'@(ServerName serverText) beamtime'@(Beamtime beamtimeText) dataSource'@(DataSource dataSourceText) instanceId'@(InstanceId instanceIdText) pipelineStep'@(PipelineStep pipelineStepText) beamline'@(Beamline beamlineText) token' = do
  consumer <-
    liftIO $
      createConsumer
        server'
        (SourcePath "")
        WithoutFilesystem
        ( SourceCredentials
            { sourceType = RawSource,
              instanceId = instanceId',
              pipelineStep = pipelineStep',
              beamtime = beamtime',
              beamline = beamline',
              dataSource = dataSource',
              token = token'
            }
        )
  streams <- liftIO $ getStreamList consumer Nothing FilterAllStreams
  pure $
    StreamSelect $
      StreamSelectData
        { _streamSelectConsumer = consumer,
          _streamSelectLogMessage = "",
          _streamSelectListWidget = listWidgetFromStreams streams,
          _streamSelectLoginFormData =
            LoginFormData
              { _loginServer = serverText,
                _loginBeamtime = beamtimeText,
                _loginInstanceId = instanceIdText,
                _loginPipelineStep = pipelineStepText,
                _loginBeamline = beamlineText,
                _loginDataSource = dataSourceText
              }
        }

brickHandleEventLogin :: Options -> BrickEvent BrickResourceName InspectorEvent -> LoginData -> EventM BrickResourceName AppState ()
brickHandleEventLogin _options (VtyEvent (EvKey KEsc _)) _loginData = halt
brickHandleEventLogin options (VtyEvent (EvKey KEnter _)) loginData = do
  let formState' :: LoginFormData
      formState' = loginData ^. loginForm . to formState
  newState <-
    initializeStreamSelect
      (ServerName (formState' ^. loginServer))
      (Beamtime (formState' ^. loginBeamtime))
      (DataSource (formState' ^. loginDataSource))
      (InstanceId (formState' ^. loginInstanceId))
      (PipelineStep (formState' ^. loginPipelineStep))
      (Beamline (formState' ^. loginBeamline))
      options.token
  put newState
brickHandleEventLogin _options e _loginData = zoom (_Login . loginForm) (handleFormEvent e)

brickHandleEvent :: Options -> BrickEvent BrickResourceName InspectorEvent -> EventM BrickResourceName AppState ()
brickHandleEvent options event = do
  currentState <- get
  case currentState of
    StreamSelect streamSelectData -> brickHandleEventStreamList event streamSelectData
    MsgSelect msgSelectData -> brickHandleEventMsgList event msgSelectData
    Login loginData -> brickHandleEventLogin options event loginData

brickAttrMap :: AppState -> AttrMap
brickAttrMap _ =
  attrMap
    defAttr
    [ (inspectorAttrFooterLine, bg blue `withForeColor` white),
      (inspectorAttrHeaderLine, bg blue `withForeColor` white),
      (inspectorAttrFocusedListItem, bg brightBlue),
      (editAttr, white `on` black),
      (editFocusedAttr, black `on` yellow)
    ]

listWidgetFromStreams :: [StreamInfo] -> GenericList BrickResourceName V.Vector StreamInfo
listWidgetFromStreams streams = list InspectorResourceStreamList (V.fromList streams) 1

brickStartEvent :: EventM BrickResourceName AppState ()
brickStartEvent = pure ()

runBrick :: Options -> IO ()
runBrick options = do
  let app =
        App
          { appDraw = brickDraw,
            appChooseCursor = brickChooseCursor,
            appHandleEvent = brickHandleEvent options,
            appStartEvent = brickStartEvent,
            appAttrMap = brickAttrMap
          }
  initialState <-
    case (,,) <$> options.server <*> options.beamtime <*> options.dataSource of
      Nothing -> do
        hn <- pack <$> getHostName
        pure $
          Login
            ( LoginData
                ( mkForm
                    ( LoginFormData
                        { _loginServer = "localhost:8400",
                          _loginBeamtime = "asapo_test",
                          _loginInstanceId = "auto",
                          _loginPipelineStep = "ps1",
                          _loginBeamline = "",
                          _loginDataSource = hn
                        }
                    )
                )
            )
      Just (server', beamtime', dataSource') ->
        initializeStreamSelect
          server'
          beamtime'
          dataSource'
          (InstanceId "auto")
          (PipelineStep "ps1")
          (Beamline "")
          options.token

  void (defaultMain app initialState)

realMain :: Options -> IO ()
realMain options = void (runBrick options)

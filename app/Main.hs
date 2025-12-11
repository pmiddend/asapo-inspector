{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE LambdaCase #-}
{-# HLINT ignore "Move brackets to avoid $" #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Main (main) where

import Asapo.Consumer (Consumer, FilesystemFlag (WithoutFilesystem), ServerName (ServerName), SourcePath (SourcePath), StreamFilter (FilterAllStreams), createConsumer, freeConsumer, getCurrentSize, getMessageDataById, getMessageMetaAndDataById, getStreamList, withGroupId)
import Asapo.Either.Consumer (MessageMeta (messageMetaId, messageMetaSize, messageMetaTimestamp), getNextAvailableMessageMeta)
import Asapo.Producer
import AsapoInspector.Types
  ( AppState (Login, MsgSelect, StreamSelect),
    ColumnWidths (ColumnWidths),
    InspectorEvent,
    InspectorResourceName (InspectorLoginBeamtime, InspectorLoginDataSource, InspectorLoginName, InspectorOpenInProgramEdit, InspectorResourceMsgList, InspectorResourceStreamList, InspectorViewViewport),
    LoginData (LoginData),
    LoginFormData (LoginFormData, loginBeamline, loginBeamtime, loginDataSource, loginInstanceId, loginPipelineStep, loginServer),
    MsgListWidget,
    MsgSelectData (MsgSelectData, msgSelectConsumer, msgSelectListWidget, msgSelectLogMessage, msgSelectPreviousStream, msgSelectProgramInput, msgSelectSelected, msgSelectStreamName),
    SizedStreamInfo (..),
    StreamListWidget,
    StreamSelectData (StreamSelectData, streamSelectConsumer, streamSelectListWidget, streamSelectLogMessage, streamSelectLoginFormData),
    loginBeamlineL,
    loginBeamtimeL,
    loginDataSourceL,
    loginFormL,
    loginInstanceIdL,
    loginPipelineStepL,
    loginServerL,
    msgListUnderlyingL,
    msgSelectConsumerL,
    msgSelectListWidgetL,
    msgSelectLogMessageL,
    msgSelectPreviousStreamL,
    msgSelectProgramInputL,
    msgSelectSelectedL,
    msgSelectStreamNameL,
    siCreatedL,
    siFinishedL,
    siLastEntryL,
    siNameL,
    siSizeL,
    streamListUnderlyingL,
    streamSelectConsumerL,
    streamSelectListWidgetL,
    streamSelectLogMessageL,
    streamSelectLoginDataL,
    _LoginL,
    _MsgSelectL,
    _StreamSelectL,
  )
import Brick (App (App, appAttrMap, appChooseCursor, appDraw, appHandleEvent, appStartEvent), AttrMap, AttrName, BrickEvent (VtyEvent), CursorLocation, EventM, ViewportType (Vertical), Widget, attrName, get, halt, on, put, showCursorNamed, style, suspendAndResume')
import Brick.AttrMap (attrMap)
import Brick.Forms (Form, editTextField, formState, handleFormEvent, newForm, renderForm, (@@=))
import Brick.Main (defaultMain)
import Brick.Types (zoom)
import Brick.Util (bg)
import Brick.Widgets.Border (border, hBorder)
import Brick.Widgets.Center (hCenter, vCenter)
import Brick.Widgets.Core as Widgets
import Brick.Widgets.Edit (editAttr, editFocusedAttr, editorText, getEditContents, handleEditorEvent, renderEditor)
import Brick.Widgets.List (GenericList (listSelected), handleListEvent, listElements, listMoveTo, listSelectedElementL)
import Brick.Widgets.TabularList.Mixed (AvailWidth (AvlW), ColHdrHeight (ColHdrH), ColWidth (ColW), Index (Ix), ListFocused (LstFcs), ListItemHeight (LstItmH), MixedColCtxt (MColC), MixedColHdr (MixedColHdr, draw, height, widths), MixedCtxt (MxdCtxt), MixedRenderers (MixedRenderers, cell, colHdr, colHdrRowHdr, rowHdr), WidthsPerRow (WsPerR), WidthsPerRowKind (WsPerRK), handleMixedListEvent, mixedTabularList, renderMixedTabularList)
import Control.Applicative (pure, (<*>), (<|>))
import Control.Monad (mapM, void)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.Loops (unfoldM)
import Data.Bool (Bool (True))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (chr, isAscii)
import Data.Either (Either (Left, Right))
import Data.Eq ((==))
import Data.Foldable (foldMap, sum)
import Data.Function (id, ($), (.))
import Data.Functor ((<$>))
import Data.Int (Int)
import Data.List (length, lookup)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (maybe)
import Data.Ord (min)
import Data.Semigroup (Semigroup ((<>)))
import Data.Sequence qualified as Seq
import Data.String (String)
import Data.Text (Text, null, pack)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TE
import Data.Time (FormatTime, TimeLocale, UTCTime, defaultTimeLocale, getCurrentTime)
import Data.Time.Format (formatTime)
import Data.Version (showVersion)
import Data.Word (Word64)
import Graphics.Vty (Event (EvKey), Key (KBS, KChar, KEnter, KEsc), black, blue, bold, brightBlue, white, withForeColor, yellow)
import Graphics.Vty.Attributes (defAttr)
import Lens.Micro (to, (%~), (&), (^.), (^?), _1)
import Lens.Micro.Pro (from, packed, view, (.=), _Just, _Show)
import Network.BSD (getHostName)
import Numeric (showHex)
import Options.Applicative qualified as Opt
import Paths_asapo_inspector (version)
import Safe (maximumBound)
import System.Directory (getTemporaryDirectory)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO (IO)
import System.Process (callCommand)
import Text.Show (Show (show))
import Prelude (Maybe (Just, Nothing), div, fromIntegral, (+), (-))

mkForm :: LoginFormData -> Form LoginFormData e InspectorResourceName
mkForm =
  let label s w = padBottom (Pad 1) $ (vLimit 1 $ hLimit 15 $ str s <+> fill ' ') <+> w
   in newForm
        [ label "Server:" @@= editTextField loginServerL InspectorLoginName (Just 1),
          label "Beamtime:" @@= editTextField loginBeamtimeL InspectorLoginBeamtime (Just 1),
          label "Datasource:" @@= editTextField loginDataSourceL InspectorLoginDataSource (Just 1)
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

type InspectorWidget = Widget InspectorResourceName

inspectorAttrHeaderLine :: AttrName
inspectorAttrHeaderLine = attrName "header-line"

inspectorAttrFooterLine :: AttrName
inspectorAttrFooterLine = attrName "footer-line"

inspectorAttrFocusedListItem :: AttrName
inspectorAttrFocusedListItem = attrName "focused-list-item"

inspectorAttrColumnHeader :: AttrName
inspectorAttrColumnHeader = attrName "column-header"

toText :: (Show a) => a -> Text
toText = pack . show

messageIdToInt :: MessageId -> Word64
messageIdToInt (MessageId i) = i

formatTimeText :: (FormatTime a) => TimeLocale -> String -> a -> Text
formatTimeText locale s = pack . formatTime locale s

binaryToAscii :: BS.ByteString -> Text
binaryToAscii = TE.decodeASCII . BS.concatMap (\c -> if isAscii (chr (fromIntegral c)) then BS.singleton c else BS8.pack ("0x" <> showHex c ""))

formatTimeDefault :: UTCTime -> Text
formatTimeDefault = formatTimeText defaultTimeLocale "%Y-%m-%d %T.%q"

streamNameToText :: StreamName -> Text
streamNameToText (StreamName n) = n

brickDraw :: AppState -> [InspectorWidget]
brickDraw (StreamSelect d) =
  let colHdr :: MixedColHdr InspectorResourceName ColumnWidths
      colHdr =
        MixedColHdr
          { draw = \_focused (MColC (Ix columnIdx)) -> withAttr inspectorAttrColumnHeader case columnIdx of
              0 -> (padRight Max (txt "Name") <+> str " ") <=> hBorder
              1 -> (padRight Max (txt "Size") <+> str " ") <=> hBorder
              2 -> (padRight Max (txt "Done?") <+> str " ") <=> hBorder
              3 -> (padRight Max (txt "Created") <+> str " ") <=> hBorder
              _ -> (padRight Max (txt "Last msg") <+> str " ") <=> hBorder,
            widths = \(ColumnWidths w) -> w,
            height = ColHdrH 2
          }
      renderCell (LstFcs focused) (MxdCtxt _row (MColC (Ix columnIndex))) streamInfo =
        (if focused then withAttr inspectorAttrFocusedListItem else id) case columnIndex of
          0 -> padRight Max (txt (streamInfo ^. siNameL . to streamNameToText)) <+> str " "
          1 -> padRight Max (txt (streamInfo ^. siSizeL . from _Show . packed)) <+> str " "
          2 -> padRight Max (txt (if streamInfo ^. siFinishedL then "☑️" else " ")) <+> str " "
          3 -> padRight Max (txt (formatTimeDefault (streamInfo ^. siCreatedL))) <+> str " "
          _ -> padRight Max (txt (formatTimeDefault (streamInfo ^. siLastEntryL))) <+> str " "
      renderers =
        MixedRenderers
          { cell = renderCell,
            rowHdr = Nothing,
            colHdr = Just colHdr,
            colHdrRowHdr = Nothing
          }
      renderedStreamList = renderMixedTabularList renderers (LstFcs True) (d ^. streamSelectListWidgetL)
      numberOfStreams = Seq.length (listElements (d ^. streamSelectListWidgetL . streamListUnderlyingL))
      headerLine =
        (d ^. streamSelectLoginDataL . loginDataSourceL)
          <> " ► "
          <> toText numberOfStreams
          <> " stream"
          <> if numberOfStreams == 1 then "" else "s"
   in [ withAttr
          inspectorAttrHeaderLine
          (Widgets.txtWrap headerLine)
          <=> renderedStreamList
          <=> (withAttr inspectorAttrFooterLine (Widgets.txtWrap "[ret] select | [r] reload list | [backspace] back | [esc] exit") <+> withAttr inspectorAttrFooterLine (Widgets.txtWrap (if null (d ^. streamSelectLogMessageL) then "  " else d ^. streamSelectLogMessageL)))
      ]
brickDraw (MsgSelect d) =
  let colHdr :: MixedColHdr InspectorResourceName ColumnWidths
      colHdr =
        MixedColHdr
          { draw = \_focused (MColC (Ix columnIdx)) -> withAttr inspectorAttrColumnHeader case columnIdx of
              0 -> (padRight Max (txt "ID") <+> str " ") <=> hBorder
              1 -> (padRight Max (txt "Size") <+> str " ") <=> hBorder
              _ -> (padRight Max (txt "Created") <+> str " ") <=> hBorder,
            widths = \(ColumnWidths w) -> w,
            height = ColHdrH 2
          }
      renderCell (LstFcs focused) (MxdCtxt _row (MColC (Ix columnIndex))) messageMeta =
        (if focused then withAttr inspectorAttrFocusedListItem else id)
          case columnIndex of
            0 -> padRight Max (txt (toText (messageIdToInt (messageMetaId messageMeta)))) <+> str " "
            1 -> padRight Max (txt (toText (messageMetaSize messageMeta))) <+> str " "
            _ -> padRight Max (txt (formatTimeDefault (messageMetaTimestamp messageMeta))) <+> str " "
      renderers =
        MixedRenderers
          { cell = renderCell,
            rowHdr = Nothing,
            colHdr = Just colHdr,
            colHdrRowHdr = Nothing
          }
      listOrContent =
        case d ^. msgSelectSelectedL of
          Just (_meta, data') ->
            viewport InspectorViewViewport Vertical (txt (binaryToAscii data'))
          Nothing ->
            renderMixedTabularList renderers (LstFcs True) (d ^. msgSelectListWidgetL)
      numberOfMessages = Seq.length (listElements (d ^. msgSelectListWidgetL . msgListUnderlyingL))
      headerLine =
        (d ^. msgSelectPreviousStreamL . streamSelectLoginDataL . loginDataSourceL)
          <> " ► "
          <> d ^. msgSelectStreamNameL . to streamNameToText
          <> " ► "
          <> toText numberOfMessages
          <> " msg"
          <> (if numberOfMessages == 1 then "" else "s")
          <> maybe "" (\selected -> " ► msg " <> toText (selected ^. _1 . to messageMetaId . to messageIdToInt)) (d ^. msgSelectSelectedL)
      footerLineBasic =
        withAttr inspectorAttrFooterLine (Widgets.txtWrap "[o] open with...  [r] reload list  [backspace] back  [esc] exit")
          <+> withAttr
            inspectorAttrFooterLine
            ( Widgets.txtWrap
                ( if null (d ^. msgSelectLogMessageL)
                    then "  "
                    else d ^. msgSelectLogMessageL
                )
            )
      footerLine =
        case d ^. msgSelectProgramInputL of
          Nothing -> footerLineBasic
          Just programInputEditor -> txt "Open in > " <+> renderEditor (hBox . (txt <$>)) True programInputEditor
   in [ withAttr inspectorAttrHeaderLine (Widgets.txtWrap headerLine)
          <=> listOrContent
          <=> footerLine
      ]
brickDraw (Login (LoginData formData)) =
  let headline = Widgets.padBottom (Pad 1) (Widgets.txt "Enter ASAP:O credentials.")
      footline = Widgets.padTop (Pad 1) (Widgets.txt "Press Enter to continue or Esc to exit.")
   in [vCenter $ hCenter $ hLimit 50 $ border $ headline <=> renderForm formData <=> footline]

brickChooseCursor :: AppState -> [CursorLocation InspectorResourceName] -> Maybe (CursorLocation InspectorResourceName)
brickChooseCursor (MsgSelect _) locations = showCursorNamed InspectorOpenInProgramEdit locations
brickChooseCursor _state _locations = Nothing

formatTime' :: (FormatTime t) => String -> t -> Text
formatTime' formatString timeValue = pack (formatTime defaultTimeLocale formatString timeValue)

retrieveMessagesForStream :: (MonadIO m) => Consumer -> StreamName -> m [MessageMeta]
retrieveMessagesForStream consumer stream = do
  liftIO $ withGroupId consumer \groupId -> unfoldM $ do
    getNextResult <- getNextAvailableMessageMeta consumer stream groupId
    case getNextResult of
      Left _ -> pure Nothing
      Right m -> pure (Just m)

listWidgetFromMsgs :: [MessageMeta] -> MsgListWidget
listWidgetFromMsgs msgs = mixedTabularList InspectorResourceMsgList (Seq.fromList msgs) (LstItmH 1) widthsPerRowKind widthsPerRow
  where
    widthsPerRowKind :: WidthsPerRowKind MessageMeta ColumnWidths
    widthsPerRowKind = WsPerRK \availableWidths elements ->
      widthHintsToActualWidths
        availableWidths
        [ WidthMinimum (maximumBound 5 ((+ 1) . Text.length . toText . messageIdToInt . messageMetaId <$> elements)),
          WidthMinimum (maximumBound 5 ((+ 1) . Text.length . toText . messageMetaSize <$> elements)),
          WidthMinimum 20
        ]
    widthsPerRow :: WidthsPerRow MessageMeta ColumnWidths
    widthsPerRow = WsPerR \(ColumnWidths columnWidths) _messageMeta -> columnWidths

brickHandleEventStreamList :: BrickEvent InspectorResourceName e -> StreamSelectData -> EventM InspectorResourceName AppState ()
brickHandleEventStreamList (VtyEvent (EvKey KEsc _)) streamSelectData = do
  liftIO (freeConsumer (streamSelectData ^. streamSelectConsumerL))
  halt
brickHandleEventStreamList (VtyEvent (EvKey KBS _)) streamSelectData = do
  liftIO (freeConsumer (streamSelectData ^. streamSelectConsumerL))
  put
    ( Login
        ( LoginData
            (mkForm (streamSelectData ^. streamSelectLoginDataL))
        )
    )
brickHandleEventStreamList (VtyEvent (EvKey KEnter _)) streamSelectData =
  case streamSelectData ^? streamSelectListWidgetL . streamListUnderlyingL . listSelectedElementL of
    Nothing -> pure ()
    Just selectedStream -> do
      let consumer = streamSelectData ^. streamSelectConsumerL
      messages <- retrieveMessagesForStream consumer (selectedStream ^. siNameL)
      currentTime <- liftIO getCurrentTime

      put
        ( MsgSelect
            ( MsgSelectData
                { msgSelectListWidget = listWidgetFromMsgs messages,
                  msgSelectLogMessage = "[" <> formatTime' "%H:%M:%S" currentTime <> "] loaded",
                  msgSelectPreviousStream = streamSelectData,
                  msgSelectConsumer = consumer,
                  msgSelectSelected = Nothing,
                  msgSelectStreamName = selectedStream ^. siNameL,
                  msgSelectProgramInput = Nothing
                }
            )
        )
brickHandleEventStreamList (VtyEvent (EvKey (KChar 'r') _)) streamSelectData = do
  streams <- getSizedStreamList (streamSelectData ^. streamSelectConsumerL)
  currentTime <- liftIO getCurrentTime
  _StreamSelectL . streamSelectLogMessageL .= "[" <> formatTime' "%H:%M:%S" currentTime <> "] reloaded"
  let currentList = streamSelectData ^. streamSelectListWidgetL . streamListUnderlyingL
      previousIndex :: Maybe Int
      previousIndex = listSelected currentList
      newIndex :: Maybe Int
      newIndex = min (length streams) <$> previousIndex
      newList = listWidgetFromStreams streams
  _StreamSelectL
    . streamSelectListWidgetL
    .= ( case newIndex of
           Nothing -> newList
           Just newIndex' -> newList & streamListUnderlyingL %~ (newIndex' `listMoveTo`)
       )
brickHandleEventStreamList (VtyEvent e) _streamSelectData = zoom (_StreamSelectL . streamSelectListWidgetL) (handleMixedListEvent e)
brickHandleEventStreamList _event _streamSelectData = pure ()

getSizedStreamList :: (MonadIO m) => Consumer -> m [SizedStreamInfo]
getSizedStreamList consumer = do
  streams <- liftIO (getStreamList consumer Nothing FilterAllStreams)
  let makeSized (StreamInfo {streamInfoLastId, streamInfoName, streamInfoFinished, streamInfoNextStream, streamInfoCreated, streamInfoLastEntry}) = do
        size <- liftIO (getCurrentSize consumer streamInfoName)
        pure
          ( SizedStreamInfo
              { siLastId = streamInfoLastId,
                siName = streamInfoName,
                siFinished = streamInfoFinished,
                siNextStream = streamInfoNextStream,
                siCreated = streamInfoCreated,
                siLastEntry = streamInfoLastEntry,
                siSize = size
              }
          )
  mapM makeSized streams

brickHandleEventMsgList :: BrickEvent InspectorResourceName e -> MsgSelectData -> EventM InspectorResourceName AppState ()
brickHandleEventMsgList (VtyEvent (EvKey (KChar 'r') _)) msgSelectData = do
  let consumer = msgSelectData ^. msgSelectConsumerL
  messages <- retrieveMessagesForStream consumer (msgSelectData ^. msgSelectStreamNameL)
  currentTime <- liftIO getCurrentTime
  _MsgSelectL . msgSelectLogMessageL .= "[" <> formatTime' "%H:%M:%S" currentTime <> "] reloaded"
  let currentList = msgSelectData ^. msgSelectListWidgetL . msgListUnderlyingL
      previousIndex :: Maybe Int
      previousIndex = listSelected currentList
      newIndex :: Maybe Int
      newIndex = min (length messages) <$> previousIndex
      newList = listWidgetFromMsgs messages
  _MsgSelectL
    . msgSelectListWidgetL
    .= ( case newIndex of
           Nothing -> newList
           Just newIndex' -> newList & msgListUnderlyingL %~ (newIndex' `listMoveTo`)
       )
brickHandleEventMsgList e@(VtyEvent (EvKey (KChar 'o') _)) msgSelectData = do
  case msgSelectData ^. msgSelectProgramInputL of
    Nothing ->
      _MsgSelectL . msgSelectProgramInputL .= Just (editorText InspectorOpenInProgramEdit (Just 1) "")
    Just _ ->
      zoom (_MsgSelectL . msgSelectProgramInputL . _Just) (handleEditorEvent e)
brickHandleEventMsgList (VtyEvent (EvKey KEsc _)) msgSelectData = do
  case msgSelectData ^. msgSelectProgramInputL of
    Nothing -> do
      liftIO (freeConsumer (msgSelectData ^. msgSelectConsumerL))
      halt
    Just _ ->
      _MsgSelectL . msgSelectProgramInputL .= Nothing
brickHandleEventMsgList e@(VtyEvent (EvKey KBS _)) msgSelectData =
  case msgSelectData ^. msgSelectSelectedL of
    Nothing ->
      case msgSelectData ^. msgSelectProgramInputL of
        Nothing -> put (StreamSelect (msgSelectData ^. msgSelectPreviousStreamL))
        Just _ -> zoom (_MsgSelectL . msgSelectProgramInputL . _Just) (handleEditorEvent e)
    Just _ -> _MsgSelectL . msgSelectSelectedL .= Nothing
brickHandleEventMsgList (VtyEvent (EvKey KEnter _)) msgSelectData =
  case msgSelectData ^. msgSelectProgramInputL of
    Just programInput -> do
      case msgSelectData ^? msgSelectListWidgetL . msgListUnderlyingL . listSelectedElementL of
        Nothing -> pure ()
        Just msg -> do
          tempDir <- liftIO getTemporaryDirectory
          data' <-
            liftIO
              ( getMessageDataById
                  (msgSelectData ^. msgSelectConsumerL)
                  (msgSelectData ^. msgSelectStreamNameL)
                  (msg ^. to messageMetaId)
              )
          currentTimeNumeric <- liftIO getCurrentTime
          let tempFileName =
                tempDir
                  </> ("asapo-msg-" <> show (messageIdToInt (messageMetaId msg)) <> "-" <> formatTime defaultTimeLocale "%s%q" currentTimeNumeric)
          liftIO (BS.writeFile tempFileName data')
          suspendAndResume' (callCommand (Text.unpack (Text.concat (getEditContents programInput)) <> " " <> tempFileName))
          _MsgSelectL . msgSelectProgramInputL .= Nothing
    Nothing ->
      case msgSelectData ^? msgSelectListWidgetL . msgListUnderlyingL . listSelectedElementL of
        Nothing -> pure ()
        Just msg -> do
          metaAndData <-
            liftIO
              ( getMessageMetaAndDataById
                  (msgSelectData ^. msgSelectConsumerL)
                  (msgSelectData ^. msgSelectStreamNameL)
                  (msg ^. to messageMetaId)
              )
          _MsgSelectL . msgSelectSelectedL .= Just metaAndData
brickHandleEventMsgList outer@(VtyEvent e) msgSelectData =
  case msgSelectData ^. msgSelectProgramInputL of
    Nothing -> zoom (_MsgSelectL . msgSelectListWidgetL . msgListUnderlyingL) (handleListEvent e)
    Just _ -> zoom (_MsgSelectL . msgSelectProgramInputL . _Just) (handleEditorEvent outer)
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
  streams <- getSizedStreamList consumer
  pure $
    StreamSelect $
      StreamSelectData
        { streamSelectConsumer = consumer,
          streamSelectLogMessage = "",
          streamSelectListWidget = listWidgetFromStreams streams,
          streamSelectLoginFormData =
            LoginFormData
              { loginServer = serverText,
                loginBeamtime = beamtimeText,
                loginInstanceId = instanceIdText,
                loginPipelineStep = pipelineStepText,
                loginBeamline = beamlineText,
                loginDataSource = dataSourceText
              }
        }

brickHandleEventLogin :: Options -> BrickEvent InspectorResourceName InspectorEvent -> LoginData -> EventM InspectorResourceName AppState ()
brickHandleEventLogin _options (VtyEvent (EvKey KEsc _)) _loginData = halt
brickHandleEventLogin options (VtyEvent (EvKey KEnter _)) loginData = do
  let formState' :: LoginFormData
      formState' = loginData ^. loginFormL . to formState
  newState <-
    initializeStreamSelect
      (ServerName (formState' ^. loginServerL))
      (Beamtime (formState' ^. loginBeamtimeL))
      (DataSource (formState' ^. loginDataSourceL))
      (InstanceId (formState' ^. loginInstanceIdL))
      (PipelineStep (formState' ^. loginPipelineStepL))
      (Beamline (formState' ^. loginBeamlineL))
      options.token
  put newState
brickHandleEventLogin _options e _loginData = zoom (_LoginL . loginFormL) (handleFormEvent e)

brickHandleEvent :: Options -> BrickEvent InspectorResourceName InspectorEvent -> EventM InspectorResourceName AppState ()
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
      (inspectorAttrColumnHeader, style bold),
      (editAttr, white `on` black),
      (editFocusedAttr, black `on` yellow)
    ]

data WidthHint = WidthExact !Int | WidthMinimum !Int
  deriving (Show)

widthHintSize :: WidthHint -> Int
widthHintSize (WidthExact a) = a
widthHintSize (WidthMinimum a) = a

widthHintsToActualWidths :: AvailWidth -> NE.NonEmpty WidthHint -> ColumnWidths
widthHintsToActualWidths (AvlW aw) hints =
  let totalMinimum :: Int
      totalMinimum = sum (widthHintSize <$> hints)
      remainingSpace :: Int
      remainingSpace = aw - totalMinimum
      isMinimum (WidthMinimum _) = 1
      isMinimum _ = 0
      spacePerFlexible = remainingSpace `div` sum (isMinimum <$> hints)
   in ColumnWidths $
        NE.toList $
          ( \case
              WidthExact x -> ColW x
              WidthMinimum x -> ColW (x + spacePerFlexible)
          )
            <$> hints

listWidgetFromStreams :: [SizedStreamInfo] -> StreamListWidget
listWidgetFromStreams streams = mixedTabularList InspectorResourceStreamList (Seq.fromList streams) (LstItmH 1) widthsPerRowKind widthsPerRow
  where
    widthsPerRowKind :: WidthsPerRowKind SizedStreamInfo ColumnWidths
    widthsPerRowKind = WsPerRK \availableWidths elements ->
      widthHintsToActualWidths
        availableWidths
        [ WidthMinimum (maximumBound 5 (streamNameLen . view siNameL <$> elements)),
          WidthMinimum (maximumBound 5 (view siSizeL <$> elements)),
          WidthMinimum 6,
          WidthMinimum 20,
          WidthMinimum 20
        ]
      where
        -- messageIdToString (MessageId i) = show i
        streamNameLen (StreamName n) = Text.length n + 1
    widthsPerRow :: WidthsPerRow SizedStreamInfo ColumnWidths
    widthsPerRow = WsPerR \(ColumnWidths columnWidths) _streamInfo -> columnWidths

brickStartEvent :: EventM InspectorResourceName AppState ()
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
                        { loginServer = "localhost:8400",
                          loginBeamtime = "asapo_test",
                          loginInstanceId = "auto",
                          loginPipelineStep = "ps1",
                          loginBeamline = "",
                          loginDataSource = hn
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

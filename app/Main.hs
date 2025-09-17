{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import Asapo.Consumer (Consumer, FilesystemFlag (WithoutFilesystem), ServerName (ServerName), SourcePath (SourcePath), StreamFilter (FilterAllStreams), getStreamList, withConsumer)
import Asapo.Producer
import AsapoInspector.Types
  ( AppState (OtherState, StreamSelect),
    BrickResourceName (InspectorResourceStreamList),
    StreamSelectData (StreamSelectData),
    streamSelectListWidget,
    streamSelectLogMessage,
    streamSelectOriginalStreams,
    _StreamSelect,
  )
import Brick (App (App, appAttrMap, appChooseCursor, appDraw, appHandleEvent, appStartEvent), AttrMap, AttrName, BrickEvent (VtyEvent), CursorLocation, EventM, Widget, attrName, get, halt)
import Brick.AttrMap (attrMap)
import Brick.Main (defaultMain)
import Brick.Types (zoom)
import Brick.Util (bg)
import Brick.Widgets.Core as Widgets
import Brick.Widgets.List (GenericList (listSelected), handleListEvent, list, listMoveTo, renderList)
import Control.Applicative (Applicative ((<*>)), pure)
import Control.Monad (void, (=<<))
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Bool (Bool (True))
import Data.Function (($), (.))
import Data.Functor ((<$>))
import Data.Int (Int)
import Data.List (length)
import Data.Ord (min)
import Data.Semigroup (Semigroup ((<>)))
import Data.String (String)
import Data.Text (Text, null, pack)
import Data.Time (FormatTime, defaultTimeLocale, getCurrentTime)
import Data.Time.Format (formatTime)
import Data.Vector qualified as V
import Graphics.Vty (Event (EvKey), Key (KChar, KEsc), blue, brightBlue, white, withForeColor)
import Graphics.Vty.Attributes (defAttr)
import Lens.Micro ((^.))
import Lens.Micro.Pro ((.=))
import Options.Applicative qualified as Opt
import System.IO (IO)
import Text.Show (Show (show))
import Prelude (Maybe (Just, Nothing))

data Options = Options
  { server :: ServerName,
    beamtime :: Beamtime,
    dataSource :: DataSource,
    token :: Token
  }

optionsParser :: Opt.Parser Options
optionsParser =
  Options
    <$> (ServerName <$> Opt.strOption (Opt.long "server" <> Opt.help "asapo server to connect to (usually something on port 8400)"))
    <*> (Beamtime <$> Opt.strOption (Opt.long "beamtime" <> Opt.help "beamtime to look for streams"))
    <*> (DataSource <$> Opt.strOption (Opt.long "data-source" <> Opt.help "data source to look for streams"))
    <*> (Token <$> Opt.strOption (Opt.long "token" <> Opt.help "asapo token to use for authentication"))

main :: IO ()
main = realMain =<< Opt.execParser opts
  where
    opts =
      Opt.info
        (optionsParser Opt.<**> Opt.helper)
        ( Opt.fullDesc
            <> Opt.progDesc "Send a string with a specified ID"
            <> Opt.header "simple-producer - a simple message sender"
        )

type InspectorWidget = Widget BrickResourceName

inspectorAttrHeaderLine :: AttrName
inspectorAttrHeaderLine = attrName "header-line"

inspectorAttrFooterLine :: AttrName
inspectorAttrFooterLine = attrName "footer-line"

inspectorAttrFocusedListItem :: AttrName
inspectorAttrFocusedListItem = attrName "focused-list-item"

brickDraw :: AppState -> [InspectorWidget]
brickDraw (StreamSelect (StreamSelectData streamsWidget streams logMessage)) =
  let renderListItem :: Bool -> StreamInfo -> InspectorWidget
      renderListItem isSelected (StreamInfo {streamInfoName = StreamName streamName}) =
        if isSelected
          then withAttr inspectorAttrFocusedListItem (Widgets.txtWrap streamName)
          else Widgets.txt streamName
   in [ withAttr inspectorAttrHeaderLine (Widgets.txtWrap (pack (show (length streams)) <> " stream(s)"))
          <=> renderList renderListItem True streamsWidget
          <=> (withAttr inspectorAttrFooterLine (Widgets.txtWrap "[r] reload list | [esc] quit") <+> withAttr inspectorAttrFooterLine (Widgets.txtWrap (if null logMessage then "  " else logMessage)))
      ]
brickDraw OtherState = []

brickChooseCursor :: AppState -> [CursorLocation BrickResourceName] -> Maybe (CursorLocation BrickResourceName)
brickChooseCursor _state _locations = Nothing

formatTime' :: (FormatTime t) => String -> t -> Text
formatTime' formatString timeValue = pack (formatTime defaultTimeLocale formatString timeValue)

brickHandleEvent :: Consumer -> BrickEvent BrickResourceName e -> EventM BrickResourceName AppState ()
brickHandleEvent _consumer (VtyEvent (EvKey KEsc _)) = halt
brickHandleEvent consumer (VtyEvent (EvKey (KChar 'r') _)) = do
  currentState <- get
  case currentState of
    StreamSelect streamSelectData -> do
      streams <- liftIO (getStreamList consumer Nothing FilterAllStreams)
      currentTime <- liftIO getCurrentTime
      _StreamSelect . streamSelectLogMessage .= "[" <> formatTime' "%H:%M:%S" currentTime <> "] reloaded"
      let currentList = streamSelectData ^. streamSelectListWidget
          previousIndex :: Maybe Int
          previousIndex = listSelected currentList
          newIndex :: Maybe Int
          newIndex = min (length streams) <$> previousIndex
      _StreamSelect . streamSelectOriginalStreams .= streams
      _StreamSelect
        . streamSelectListWidget
        .= ( case newIndex of
               Nothing -> listWidgetFromStreams streams
               Just newIndex' -> newIndex' `listMoveTo` listWidgetFromStreams streams
           )
    _ -> pure ()
brickHandleEvent _consumer (VtyEvent e) = zoom (_StreamSelect . streamSelectListWidget) (handleListEvent e)
brickHandleEvent _consumer _event = pure ()

brickStartEvent :: EventM BrickResourceName AppState ()
brickStartEvent = pure ()

brickAttrMap :: AppState -> AttrMap
brickAttrMap _ =
  attrMap
    defAttr
    [ (inspectorAttrFooterLine, bg blue `withForeColor` white),
      (inspectorAttrHeaderLine, bg blue `withForeColor` white),
      (inspectorAttrFocusedListItem, bg brightBlue)
    ]

listWidgetFromStreams :: [StreamInfo] -> GenericList BrickResourceName V.Vector StreamInfo
listWidgetFromStreams streams = list InspectorResourceStreamList (V.fromList streams) 1

runBrick :: Consumer -> [StreamInfo] -> IO ()
runBrick consumer initialStreams = do
  let app =
        App
          { appDraw = brickDraw,
            appChooseCursor = brickChooseCursor,
            appHandleEvent = brickHandleEvent consumer,
            appStartEvent = brickStartEvent,
            appAttrMap = brickAttrMap
          }
      initialState =
        StreamSelect
          ( StreamSelectData
              (listWidgetFromStreams initialStreams)
              initialStreams
              ""
          )
  void (defaultMain app initialState)

realMain :: Options -> IO ()
realMain (Options {server, beamtime, dataSource, token}) = void $
  withConsumer
    server
    (SourcePath "")
    WithoutFilesystem
    ( SourceCredentials
        { sourceType = RawSource,
          instanceId = InstanceId "auto",
          pipelineStep = PipelineStep "ps1",
          beamtime = beamtime,
          beamline = Beamline "",
          dataSource = dataSource,
          token
        }
    )
    \consumer -> do
      streams <- getStreamList consumer Nothing FilterAllStreams
      runBrick consumer streams

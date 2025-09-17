{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Asapo.Consumer (Consumer, FilesystemFlag (WithoutFilesystem), ServerName (ServerName), SourcePath (SourcePath), StreamFilter (FilterAllStreams), getStreamList, withConsumer)
import Asapo.Producer
import AsapoInspector.Types
  ( AppState (OtherState, StreamSelect),
    BrickResourceName (InspectorResourceStreamList),
    StreamSelectData (StreamSelectData),
    streamSelectListWidget,
    streamSelectOriginalStreams,
    _StreamSelect,
  )
import Brick (App (App, appAttrMap, appChooseCursor, appDraw, appHandleEvent, appStartEvent), AttrMap, BrickEvent (VtyEvent), CursorLocation, EventM, Widget, halt)
import Brick.AttrMap (attrMap)
import Brick.Main (defaultMain)
import Brick.Types (zoom)
import Brick.Widgets.Core as Widgets
import Brick.Widgets.List (GenericList, handleListEvent, list, renderList)
import Control.Applicative (Applicative ((<*>)), pure)
import Control.Monad (void, (=<<))
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Bool (Bool (True))
import Data.Function (($), (.))
import Data.Functor ((<$>))
import Data.List (length)
import Data.Semigroup (Semigroup ((<>)))
import Data.Text (pack)
import Data.Vector qualified as V
import Graphics.Vty (Event (EvKey), Key (KChar, KEsc))
import Graphics.Vty.Attributes (defAttr)
import Lens.Micro.Pro ((.=))
import Options.Applicative qualified as Opt
import System.IO (IO)
import Text.Show (Show (show))
import Prelude (Maybe (Nothing))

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

brickDraw :: AppState -> [InspectorWidget]
brickDraw (StreamSelect (StreamSelectData streamsWidget streams)) =
  let renderListItem :: Bool -> StreamInfo -> InspectorWidget
      renderListItem _isSelected (StreamInfo {streamInfoName = StreamName streamName}) = Widgets.txt streamName
   in [ Widgets.txt (pack (show (length streams)) <> " stream(s)")
          <=> renderList renderListItem True streamsWidget
      ]
brickDraw OtherState = []

brickChooseCursor :: AppState -> [CursorLocation BrickResourceName] -> Maybe (CursorLocation BrickResourceName)
brickChooseCursor _state _locations = Nothing

brickHandleEvent :: Consumer -> BrickEvent BrickResourceName e -> EventM BrickResourceName AppState ()
brickHandleEvent _consumer (VtyEvent (EvKey KEsc _)) = halt
brickHandleEvent consumer (VtyEvent (EvKey (KChar 'r') _)) = do
  streams <- liftIO (getStreamList consumer Nothing FilterAllStreams)
  _StreamSelect . streamSelectOriginalStreams .= streams
  _StreamSelect . streamSelectListWidget .= listWidgetFromStreams streams
brickHandleEvent _consumer (VtyEvent e) = zoom (_StreamSelect . streamSelectListWidget) (handleListEvent e)
brickHandleEvent _consumer _event = pure ()

brickStartEvent :: EventM BrickResourceName AppState ()
brickStartEvent = pure ()

brickAttrMap :: AppState -> AttrMap
brickAttrMap _ = attrMap defAttr []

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

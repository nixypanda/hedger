module Hedger.Interface.HTTP.Endpoints.Events (
    EventsAPI,
    HeartbeatInterval (..),
    eventsApplicationWithHeartbeat,
    eventsServer,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Data.ByteString.Builder (Builder, byteString)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text.Encoding qualified as TextEncoding
import Network.Wai qualified as Wai
import Network.Wai.EventSource (ServerEvent (..), eventSourceAppIO)
import Servant

import Hedger.Application.AppM (Env)
import Hedger.Application.Events (
    EventState (..),
    EventStateId (..),
    Resumption (..),
    StateSubscription,
    awaitNextState,
    eventStateId,
    missedState,
    subscribeToStates,
 )

type EventsAPI = "events" :> Raw

newtype HeartbeatInterval
    = HeartbeatInterval Int

-- The request-id header is shared by the whole v1 group but does not apply to a
-- raw streaming response, so it is ignored here.
eventsServer :: Env -> Maybe Text -> Server EventsAPI
eventsServer environment _requestId =
    Tagged (eventsApplicationWithHeartbeat heartbeatInterval environment)

eventsApplicationWithHeartbeat :: HeartbeatInterval -> Env -> Application
eventsApplicationWithHeartbeat interval environment request sendResponse = do
    (subscription, resumption) <- subscribeToStates environment (lastEventId request)
    -- The first event answers the subscription itself; the rest follow the store.
    opening <- newIORef (Just (resumptionEvent resumption))
    let nextEvent =
            atomicModifyIORef' opening (Nothing,)
                >>= maybe (nextServerEvent interval subscription) pure
    eventSourceAppIO nextEvent request sendResponse

lastEventId :: Wai.Request -> Maybe EventStateId
lastEventId request = do
    raw <- lookup "Last-Event-ID" (Wai.requestHeaders request)
    either (const Nothing) (Just . EventStateId) (TextEncoding.decodeUtf8' raw)

{- | An event without data is not dispatched by the browser, yet its id is
remembered and sent back on reconnection. That lets a client that connected once
detect a missed change without being told to refresh on its first connection.
-}
resumptionEvent :: Resumption -> ServerEvent
resumptionEvent resumption =
    case resumption of
        UpToDate (EventStateId current) -> ServerEvent Nothing (Just (textData current)) []
        Missed state -> stateEvent state

nextServerEvent :: HeartbeatInterval -> StateSubscription -> IO ServerEvent
nextServerEvent (HeartbeatInterval interval) subscription = do
    result <- race (awaitNextState subscription) (threadDelay interval)
    case result of
        Left state -> pure (stateEvent state)
        Right () ->
            maybe (CommentEvent (byteString "heartbeat")) stateEvent <$> missedState subscription

stateEvent :: EventState -> ServerEvent
stateEvent state =
    ServerEvent (Just (byteString name)) (Just (textData identifier)) [payload]
  where
    EventStateId identifier = eventStateId state
    (name, payload) =
        case state of
            EventRevision revision -> ("revision", textData revision)
            EventStale _ -> ("state", byteString "stale")
            EventUnavailable -> ("state", byteString "unavailable")

heartbeatInterval :: HeartbeatInterval
heartbeatInterval = HeartbeatInterval 15000000

textData :: Text -> Builder
textData = byteString . TextEncoding.encodeUtf8

{-# LANGUAGE NumericUnderscores #-}

-- | GraphQL over Server-Sent Events, in the "distinct connections mode" of
-- https://github.com/enisdenjo/graphql-sse/blob/master/PROTOCOL.md:
-- a request carries a single operation, and its results are the response.
module Hasura.GraphQL.Transport.SSE
  ( sseOr,

    -- * exported for testing
    closeOnExpiry,
    followOperation,
    forwardMessages,
    StreamPreference (..),
    streamPreference,
    encodeSSE,
    keepAliveComment,
  )
where

import Control.Concurrent (myThreadId)
import Control.Concurrent.Async qualified as A
import Control.Concurrent.Extended (sleep)
import Control.Concurrent.STM qualified as STM
import Control.Exception.Lifted
import Control.Monad.Trans.Control (MonadBaseControl)
import Data.Aeson qualified as J
import Data.Aeson.Encoding qualified as J
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.HashSet qualified as Set
import Data.IORef
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import Data.UUID qualified as UUID
import Data.UUID.V4 qualified as UUID
import Hasura.App.State
import Hasura.Authentication.Headers (requestIdHeader)
import Hasura.Authentication.User (ExtraUserInfo (..))
import Hasura.Backends.DataConnector.Agent.Client (AgentLicenseKey)
import Hasura.Base.Error
import Hasura.CredentialCache
import Hasura.EncJSON (encJToLBS)
import Hasura.GraphQL.Execute qualified as E
import Hasura.GraphQL.Execute.Subscription.State qualified as ES
import Hasura.GraphQL.Logging (MonadExecutionLog, MonadQueryLog)
import Hasura.GraphQL.ParameterizedQueryHash (ParameterizedQueryHashList (..))
import Hasura.GraphQL.Transport.HTTP (MonadExecuteQuery)
import Hasura.GraphQL.Transport.HTTP.Protocol
import Hasura.GraphQL.Transport.WebSocket
import Hasura.GraphQL.Transport.WebSocket.Protocol
import Hasura.GraphQL.Transport.WebSocket.Server qualified as WS
import Hasura.GraphQL.Transport.WebSocket.Types
import Hasura.Logging qualified as L
import Hasura.Metadata.Class
import Hasura.Prelude
import Hasura.QueryTags
import Hasura.RQL.Types.Common (MetricsConfig (..))
import Hasura.RQL.Types.OpenTelemetry (getOtelTracesPropagator)
import Hasura.RQL.Types.SchemaCache
import Hasura.Server.AppStateRef
import Hasura.Server.Auth (UserAuthentication (..), compareAuthMode)
import Hasura.Server.Init.Config (API (..), KeepAliveDelay (..))
import Hasura.Server.Limits (HasResourceLimits)
import Hasura.Server.Logging
import Hasura.Server.Middleware (corsMiddleware, dateHeaderMiddleware)
import Hasura.Server.Rest (maskRequestUrl)
import Hasura.Server.Types
import Hasura.Server.Utils (fmapL)
import Hasura.Services.Network
import Hasura.Tracing qualified as Tracing
import Language.GraphQL.Draft.Syntax qualified as G
import Network.HTTP.Media qualified as HTTP
import Network.HTTP.Types qualified as HTTP
import Network.Wai.Extended qualified as Wai
import Network.WebSockets qualified as WebSockets
import Refined (Positive, Refined, unrefine)
import StmContainers.Map qualified as STMMap

data StreamPreference
  = StreamNever
  | -- | The client accepts JSON as well. Clients such as urql list
    -- @text/event-stream@ for every operation, but expect JSON for queries.
    StreamSubscriptions
  | StreamAlways
  deriving (Eq, Show)

streamPreference :: [HTTP.Header] -> StreamPreference
streamPreference headers
  | "text/event-stream" `notElem` accepted = StreamNever
  | any (`elem` jsonTypes) accepted = StreamSubscriptions
  | otherwise = StreamAlways
  where
    accepted =
      [ HTTP.mainType mediaType <> "/" <> HTTP.subType mediaType
      | (name, value) <- headers,
        name == HTTP.hAccept,
        -- parsed one by one, as a malformed range would invalidate the others
        range <- B8.split ',' value >>= fold . HTTP.parseQuality,
        HTTP.isAcceptable range,
        let mediaType = HTTP.qualityData range
      ]
    jsonTypes =
      [ "application/json",
        "application/graphql-response+json",
        "application/graphql+json",
        "application/*",
        "*/*"
      ]

encodeSSE :: ServerMsg -> BL.ByteString
encodeSSE = \case
  SMNext (DataMsg _ response) -> next response
  SMData (DataMsg _ response) -> next response
  SMErr (ErrorMsg _ errors) -> event "next" (J.encodingToLazyByteString errors) <> complete
  SMComplete _ -> complete
  -- the remaining messages only exist in the websocket protocols
  _ -> keepAliveComment
  where
    next = event "next" . encJToLBS . encodeGQResp
    complete = event "complete" ""
    event name payload = "event: " <> name <> "\ndata: " <> onOneLine payload <> "\n\n"
    -- Unescaped line breaks are insignificant whitespace in JSON, but clients
    -- such as urql only read the first data line of an event.
    onOneLine = BL8.map (\c -> if c == '\n' || c == '\r' then ' ' else c)

-- | Ignored by clients, but keeps the connection open, and makes us notice
-- when the client is gone.
keepAliveComment :: BL.ByteString
keepAliveComment = ":\n\n"

-- | Answers requests for an event stream, and leaves all others to the given
-- application. This sits next to the websocket server for the same reason: the
-- response lives as long as the subscription, which Spock is not made for.
sseOr ::
  forall m impl.
  ( MonadIO m,
    MonadBaseControl IO m,
    UserAuthentication m,
    HttpLog m,
    E.MonadGQLExecutionCheck m,
    MonadQueryLog m,
    MonadExecutionLog m,
    Tracing.MonadTrace m,
    MonadExecuteQuery m,
    MonadMetadataStorage m,
    MonadQueryTags m,
    HasResourceLimits m,
    ProvidesNetwork m,
    MonadGetPolicies m
  ) =>
  (forall a. m a -> IO a) ->
  HashSet (L.EngineLogType L.Hasura) ->
  WSServerEnv impl ->
  Refined Positive Int ->
  Maybe (CredentialCache AgentLicenseKey) ->
  (BL.ByteString -> Either QErr (J.Value, ExtQueryReqs)) ->
  Wai.Middleware
sseOr lowerIO enabledLogTypes serverEnv queueSize licenseKeyCache parseRequest app req respond
  | Wai.requestMethod req /= HTTP.methodPost || Wai.rawPathInfo req /= "/v1/graphql" || preference == StreamNever =
      app req respond
  | otherwise = do
      appContext <- getAppContext appStateRef
      if not $ Set.member GRAPHQL $ acEnabledAPIs appContext
        then app req respond
        else do
          body <- Wai.strictRequestBody req
          let bytes = BL.toStrict body
              request = parseRequest body
              -- The first check spares other operations from being decoded twice
              asksForSubscription = "subscription" `B8.isInfixOf` bytes && any (isSubscription . snd) request
          if preference == StreamAlways || asksForSubscription
            then serveStream appContext body request
            else do
              -- the application wants to read the body again
              remaining <- newIORef bytes
              app (Wai.setRequestBodyChunks (atomicModifyIORef' remaining (mempty,)) req) respond
  where
    preference = streamPreference $ Wai.requestHeaders req
    appStateRef = _wseAppStateRef serverEnv
    logger = _wseLogger serverEnv
    loggingSettings = _wseLoggingSettings serverEnv

    serveStream appContext body request = do
      (requestId, headers) <- getRequestId $ Wai.requestHeaders req
      -- What the auth webhook gets to see. Persisted queries are refused anyway.
      let webhookRequest = case request of
            Right (_, EqrGQLReq plainRequest) -> Just plainRequest
            _ -> Nothing
          authMode = acAuthMode appContext
          prepare authResult parsedRequest = do
            (userInfo, tokenExpiry, _, _) <- authResult
            operation <- parsedRequest >>= singleOperation . snd
            pure (WsClientState userInfo tokenExpiry headers $ Wai.getSourceFromFallback req, operation)
      authResult <- lowerIO $ traced requestId headers $ logUnexpectedException requestId do
        authResult <- resolveUserInfo logger (_wseHManager serverEnv) headers authMode webhookRequest
        logRequest body request requestId authResult $ prepare authResult request
        pure authResult
      requestThread <- myThreadId
      let responseHeaders =
            [ ("Content-Type", "text/event-stream; charset=utf-8"),
              ("Cache-Control", "no-cache"),
              -- nginx buffers responses unless told otherwise
              ("X-Accel-Buffering", "no"),
              (requestIdHeader, txtToBs $ unRequestId requestId)
            ]
              <> either (const []) (\(_, _, authHeaders, _) -> authHeaders) authResult
          response = Wai.responseStream HTTP.status200 responseHeaders $ \write flush -> do
            let send bytes = write (BB.lazyByteString bytes) >> flush
            -- lets the client and any proxies know right away that this is a stream
            send keepAliveComment
            case prepare authResult $ fmapL graphqlRequestDecodeErrorResponse request of
              Left err -> send $ encodeSSE $ SMErr $ ErrorMsg (unsafeMkOperationId "") $ encodeGQErr HideInternalErrors err
              Right (clientState, operation) ->
                runOperation requestId authMode clientState operation send
                  -- Over HTTP/2 this is a thread of its own. If only that fails, the
                  -- stream isn't reset until the client has made room for what is queued.
                  `catch` \(e :: AsyncException) -> throwTo requestThread e >> throwIO e
      -- the middlewares that Spock applies to its responses
      corsMiddleware (_wseCorsPolicy serverEnv) (dateHeaderMiddleware $ \_ respond' -> respond' response) req respond

    -- Everything from here on runs as part of the response, so that a
    -- subscription can't outlive a client that is already gone.
    runOperation requestId authMode clientState operation send = do
      connState <- STM.newTVarIO $ CSInitialised clientState
      operations <- STMMap.newIO
      operationId <- unsafeMkOperationId . UUID.toText <$> UUID.nextRandom
      let connData = WSConnData connState operations ERTGraphqlCompliant E.QueryHasura
          startOperation conn =
            traced requestId (wscsReqHeaders clientState)
              $ logUnexpectedException requestId
              $ start conn
              $ StartMsg operationId operation
      WS.withDetachedConn (_wseServer serverEnv) (_wsePrometheusMetrics serverEnv) queueSize encodeSSE connData $ \conn closed nextMessage -> do
        -- Now that the connection is registered, it is closed when the auth mode
        -- changes. That may already have happened since the authentication.
        -- As over websockets, rotated JWKs don't count as a change.
        isAuthModeCurrent <- compareAuthMode authMode . acAuthMode =<< getAppContext appStateRef
        when isAuthModeCurrent
          $ closeOnExpiry (wscsTokenExpTime clientState) closed
          $ \closedOrExpired ->
            -- This only runs once the starter has ended, so it finds any subscription
            flip finally (lowerIO $ closeConnection conn operationId)
              -- see the note about async exceptions in Hasura.GraphQL.Transport.WebSocket
              $ A.withAsync (lowerIO $ mask_ $ startOperation conn)
              $ \starter -> followOperation starter send keepAliveMicros closedOrExpired nextMessage

    start conn startMsg = do
      appContext <- liftIO $ getAppContext appStateRef
      schemaCache <- liftIO $ getSchemaCache appStateRef
      let captureVariables =
            if _mcAnalyzeQueryVariables (scMetricsConfig schemaCache)
              then CaptureQueryVariables
              else DoNotCaptureQueryVariables
      onStart
        enabledLogTypes
        licenseKeyCache
        serverEnv
        conn
        captureVariables
        startMsg
        sseActions
        (acResponseInternalErrorsConfig appContext)
        (acHeaderPrecedence appContext)
        (acRedactActionHandlerLogs appContext)
        (acTraceQueryStatus appContext)

    -- Authentication and the start of the operation are traced separately, as
    -- over websockets. A subscription outlives both.
    traced :: RequestId -> [HTTP.Header] -> m a -> m a
    traced requestId headers action = do
      schemaCache <- liftIO $ getSchemaCache appStateRef
      tracingContext <- liftIO $ Tracing.extract (getOtelTracesPropagator $ scOpenTelemetryConfig schemaCache) headers
      Tracing.newTraceWith tracingContext (_wseTraceSamplingPolicy serverEnv) "/v1/graphql" do
        Tracing.attachMetadata [("request_id", unRequestId requestId)]
        action

    logUnexpectedException :: RequestId -> m a -> m a
    logUnexpectedException requestId action =
      action `catch` \(e :: SomeException) -> do
        -- we are being cancelled if it is an async exception
        when (isNothing $ fromException @SomeAsyncException e)
          $ L.unLoggerTracing logger
          $ L.UnhandledInternalErrorLog
          $ ErrorCall
          $ "Exception raised in request "
          <> T.unpack (unRequestId requestId)
          <> ": "
          <> show e
        throwIO e

    -- Stopping a poller can be interrupted, which would leave it running
    closeConnection conn operationId = uninterruptibleMask_ $ do
      -- onClose leaves these alone, and they would restart the live query later
      liftIO $ ES.removeAsyncActionLiveQuery (ES._ssAsyncActions $ _wseSubscriptionState serverEnv) operationId
      granularMetrics <- runGetPrometheusMetricsGranularity
      onClose logger (_wseServerMetrics serverEnv) (_wsePrometheusMetrics serverEnv) (_wseSubscriptionState serverEnv) conn granularMetrics

    logRequest body request requestId authResult result = do
      schemaCache <- liftIO $ getSchemaCache appStateRef
      let userInfoM = either (const Nothing) (\(userInfo, _, _, _) -> Just userInfo) authResult
          extraUserInfo = either (const $ ExtraUserInfo Nothing) (\(_, _, _, extra) -> extra) authResult
          loggedReq = maskRequestUrl (_lsLogMaskedVariables loggingSettings) (scEndpoints schemaCache) req
          loggedBody = (body, either (const Nothing) (Just . fst) request)
          metadata = buildHttpLogMetadata @m (CommonHttpLogMetadata RequestModeSingle Nothing, PQHSetEmpty) extraUserInfo
      case result of
        -- the response is a stream either way
        Left err -> logHttpError logger loggingSettings userInfoM requestId loggedReq loggedBody err {qeStatus = HTTP.status200} Nothing Nothing (Wai.requestHeaders req) metadata True HideInternalErrors
        Right _ -> logHttpSuccess logger loggingSettings userInfoM requestId loggedReq loggedBody "" "" Nothing Nothing (Wai.requestHeaders req) metadata True

    -- Over HTTP/2, Warp ends responses that are idle for
    -- HASURA_GRAPHQL_SERVER_TIMEOUT (30 seconds by default), which websockets
    -- are not subject to.
    keepAliveMicros =
      let configured = seconds $ unrefine $ unKeepAliveDelay $ _wseKeepAliveDelay serverEnv
       in round $ 1_000_000 * max 1 (min 10 configured)

-- | Closes the connection at the given time, even if messages are still queued.
closeOnExpiry :: Maybe UTCTime -> STM.STM () -> (STM.STM () -> IO ()) -> IO ()
closeOnExpiry Nothing closed action = action closed
closeOnExpiry (Just expiry) closed action = do
  now <- getCurrentTime
  -- 'sleep' would overflow for tokens that practically never expire
  let remaining = min (days 365) $ convertDuration $ diffUTCTime expiry now
  -- Not 'STM.registerDelay': its timers stay around after the stream has ended
  A.withAsync (sleep remaining) $ \expired -> action $ A.waitSTM expired `STM.orElse` closed

-- | Sends the messages of an operation that was started with the given thread,
-- which for a query or mutation only ends once that is done. Fails if it does.
followOperation :: A.Async () -> (BL.ByteString -> IO ()) -> Int -> STM.STM () -> STM.STM WS.WSQueueResponse -> IO ()
followOperation starter send keepAliveMicros closed nextMessage = do
  -- Not 'A.link': its exception could arrive after this request is done
  forwardMessages send keepAliveMicros closed
    $ nextMessage
    `STM.orElse` (A.waitSTM starter >> STM.retry)
  -- The last message is sent before onStart has written its logs, and
  -- cancelling it at that point loses them, along with those of others.
  STM.atomically $ A.waitSTM starter `STM.orElse` closed

-- | Sends messages until the operation or the connection ends.
forwardMessages :: (BL.ByteString -> IO ()) -> Int -> STM.STM () -> STM.STM WS.WSQueueResponse -> IO ()
forwardMessages send keepAliveMicros closed nextMessage = loop
  where
    loop = do
      idle <- STM.registerDelay keepAliveMicros
      next <-
        STM.atomically
          -- No complete event: the operation isn't done, clients should reconnect
          $ (Nothing <$ closed)
          `STM.orElse` (Just . (WS._wsqrMessage &&& WS._wsqrIsFinal) <$> nextMessage)
          `STM.orElse` (Just (keepAliveComment, False) <$ (STM.readTVar idle >>= STM.check))
      for_ next $ \(bytes, isFinal) -> do
        sendUnlessClosed bytes
        unless isFinal loop

    -- The client decides how long a write takes. Interrupting one has to fail,
    -- as Warp would otherwise end the response as if it was complete. It doesn't
    -- report 'ThreadKilled', and over HTTP/1.1 closes the connection.
    sendUnlessClosed bytes =
      A.withAsync (send bytes) $ \write ->
        STM.atomically $ A.waitSTM write `STM.orElse` (closed >> STM.throwSTM ThreadKilled)

sseActions :: WS.WSActions WSConnData
sseActions =
  WS.WSActions
    { WS._wsaPostExecErrMessageAction = \conn operationId err ->
        sendControlMsg conn $ SMErr $ ErrorMsg operationId $ J.pairs $ J.pair "errors" $ encodeGQExecError err,
      -- The next two respond to violations of the websocket protocols
      WS._wsaOnErrorMessageAction = \_ _ _ -> pure (),
      WS._wsaConnectionCloseAction = \_ _ _ -> pure (),
      -- 'forwardMessages' takes care of this
      WS._wsaKeepAliveAction = \_ -> pure (),
      WS._wsaGetDataMessageType = SMNext,
      WS._wsaAcceptRequest = WebSockets.defaultAcceptRequest,
      WS._wsaErrorMsgFormat = J.pairs . J.pair "errors" . J.list id
    }

singleOperation :: ExtQueryReqs -> Either QErr GQLReqUnparsed
singleOperation = \case
  EqrGQLReq (GQLSingleRequest operation) -> Right operation
  EqrGQLReq (GQLBatchedReqs _) -> throw400 NotSupported "batched operations are not supported over server-sent events"
  EqrAPQReq _ -> throw400 NotSupported "PersistedQueryNotSupported"

-- | This runs before the authentication, so it doesn't inline fragments, which
-- 'getSingleOperation' does. If no single operation is selected, the
-- application gets to report that.
isSubscription :: ExtQueryReqs -> Bool
isSubscription = \case
  EqrGQLReq (GQLSingleRequest request)
    | Right parsed <- toParsed request,
      ([], operations, _) <- G.partitionExDefs $ unGQLExecDoc $ _grQuery parsed ->
        let isSelected operation = all ((== G._todName operation) . Just . _unOperationName) $ _grOperationName request
         in map G._todType (filter isSelected operations) == [G.OperationTypeSubscription]
  _ -> False

{-|
Module      : Bot.LLM.GeminiInteractions
Description : Gemini Interactions API wire format and streaming
Stability   : experimental

Stateless transport: every request replays the local transcript as a @Step@
array with @store = false@; model-generated steps (thoughts with signatures,
model output and function calls) are preserved verbatim as provider state.
-}

module Bot.LLM.GeminiInteractions
  ( askStreaming
  , requestPayload
  , httpRequest
  , streamFromPayloads
  ) where

import Bot.Prelude hiding (state)
import Control.Monad (foldM)
import qualified Bot.Effect.HTTP as HTTP
import Bot.LLM.Gemini (isGeminiFile, maxRequestBytes, resolveImages)
import Bot.LLM.ImageInput (parseDataImage)
import Bot.LLM.Provider (ChatProviderConfig (..))
import Bot.LLM.Stream
import Bot.LLM.Types
import Bot.Util.Time (secondsToMicroseconds)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Effectful.Resource as Resource
import qualified Network.HTTP.Client as Client
import qualified Streaming.Prelude as S

providerName :: Text
providerName = "gemini_interactions"

requestPayload :: ChatProviderConfig -> [FunctionTool] -> [ChatMessage] -> Either Text A.Value
requestPayload cfg tools messages = parse $ do
  let model = fromMaybe cfg.model (T.stripPrefix "models/" cfg.model)
  when (T.null model) (fail "Gemini Interactions model is empty")
  system <- concat <$> traverse (textOnly . (.content)) (filter isSystem messages)
  (_, reversed) <- foldM message (Map.empty, []) (filter (not . isSystem) messages)
  pure $ A.object $
    [ "model" A..= model
    , "input" A..= concat (reverse reversed)
    , "stream" A..= True
    , "store" A..= False
    , "generation_config" A..= A.object
        (["max_output_tokens" A..= cfg.maxTokens] <>
          ["thinking_level" A..= cfg.reasoningEffort | not (T.null cfg.reasoningEffort)])
    ] <> ["system_instruction" A..= T.intercalate "\n\n" system | not (null system)]
      <> ["tools" A..= map tool tools | not (null tools)]
  where
    isSystem msg = msg.role `elem` ["system", "developer"]
    tool FunctionTool{name, description, parameters} = A.object
      ["type" A..= A.String "function", "name" A..= name, "description" A..= description, "parameters" A..= parameters]
    message (pending, acc) msg = case msg.role of
      "assistant" -> do
        steps <- case msg.providerState of
          Just opaque | opaque.provider == providerName -> pure opaque.blocks
          _ -> do
            text <- T.concat <$> textOnly msg.content
            calls <- traverse historicalCall msg.toolCalls
            pure ([modelOutput text | not (T.null text)] <> calls)
        calls <- catMaybes <$> traverse stepCall steps
        unless (length calls == length msg.toolCalls) (fail "Gemini Interactions transcript call/state mismatch")
        for_ (zip msg.toolCalls calls) $ \(call, (ident, name, _)) ->
          unless (call.id == ident && call.name == name) (fail "Gemini Interactions transcript function identity mismatch")
        let bindings = Map.fromList [(call.id, call.name) | call <- msg.toolCalls]
        pure (Map.union bindings pending, steps : acc)
      "tool" -> do
        callId <- maybe (fail "Gemini Interactions tool result is missing tool_call_id") pure msg.toolCallId
        name <- maybe (fail "Gemini Interactions tool result has no matching function call") pure (Map.lookup callId pending)
        result <- T.intercalate "\n" <$> textOnly msg.content
        let functionResult = A.object
              [ "type" A..= A.String "function_result", "call_id" A..= callId
              , "name" A..= name, "result" A..= result ]
        pure (Map.delete callId pending, [functionResult] : acc)
      role | role == "user" || role == "synthetic" -> do
        content <- traverse contentPart (parts msg.content)
        pure (pending, [A.object ["type" A..= A.String "user_input", "content" A..= content] | not (null content)] : acc)
      _ -> fail "Unsupported Gemini Interactions transcript role"
    historicalCall call = do
      args <- either fail pure (A.eitherDecodeStrict' (TE.encodeUtf8 call.arguments))
      _ <- A.withObject "Gemini Interactions function arguments" pure args
      pure $ A.object
        ["type" A..= A.String "function_call", "id" A..= call.id, "name" A..= call.name, "arguments" A..= args]

modelOutput :: Text -> A.Value
modelOutput text = A.object ["type" A..= A.String "model_output", "content" A..= [textContent text]]

textContent :: Text -> A.Value
textContent t = A.object ["type" A..= A.String "text", "text" A..= t]

parts :: Maybe MessageContent -> [ContentPart]
parts = \case
  Nothing -> []
  Just (TextContent t) -> [TextPart t | not (T.null t)]
  Just (PartsContent ps) -> ps

textOnly :: Maybe MessageContent -> A.Parser [Text]
textOnly content = traverse
  (\case TextPart t -> pure t; _ -> fail "Gemini Interactions system, assistant and tool messages must be text")
  (parts content)

contentPart :: ContentPart -> A.Parser A.Value
contentPart = \case
  TextPart t -> pure (textContent t)
  ImageUrlPart url
    | "data:" `T.isPrefixOf` url -> do
        (mime, encoded) <- parseDataImage url
        pure $ A.object ["type" A..= A.String "image", "data" A..= encoded, "mime_type" A..= mime]
    | isGeminiFile url -> pure $ A.object ["type" A..= A.String "image", "uri" A..= url]
    | otherwise -> fail "Gemini Interactions image URL must be resolved to inline data or a Gemini file URI"

-- | A function_call step's identity and arguments; Nothing for other steps.
stepCall :: A.Value -> A.Parser (Maybe (Text, Text, A.Value))
stepCall = A.withObject "Gemini Interactions step" $ \o -> do
  kind <- o A..: "type" :: A.Parser Text
  if kind /= "function_call" then pure Nothing else do
    ident <- o A..: "id"
    name <- o A..: "name"
    args <- o A..:? "arguments" A..!= A.object []
    _ <- A.withObject "Gemini Interactions function arguments" pure args
    when (T.null ident || T.null name) (fail "Empty Gemini Interactions function identity")
    pure (Just (ident, name, args))

httpRequest :: ChatProviderConfig -> Text -> A.Value -> IO Client.Request
httpRequest cfg key payload = do
  base <- Client.parseRequest (T.unpack (T.dropWhileEnd (== '/') cfg.baseUrl <> "/interactions?alt=sse"))
  pure base
    { Client.method = "POST"
    , Client.requestHeaders = [("x-goog-api-key", TE.encodeUtf8 key), ("Content-Type", "application/json"), ("Accept", "text/event-stream")]
    , Client.requestBody = Client.RequestBodyLBS (A.encode payload)
    , Client.responseTimeout = Client.responseTimeoutMicro (secondsToMicroseconds (toInteger cfg.requestTimeout))
    , Client.redirectCount = 0
    }

askStreaming :: (HTTP.HTTP :> es, IOE :> es, Resource.Resource :> es)
  => ChatProviderConfig -> [FunctionTool] -> [ChatMessage] -> Stream (Of Text) (Eff es) ChatAnswer
askStreaming cfg tools messages = do
  key <- lift $ maybe (throwIO (LLMException "Gemini API key is not configured")) pure cfg.apiKey
  resolved <- lift (resolveImages cfg messages)
  payload <- lift $ either (throwIO . LLMException) pure (requestPayload cfg tools resolved)
  when (BL.length (A.encode payload) > fromIntegral maxRequestBytes) $
    lift (throwIO (LLMException "Gemini inline request exceeds 20 MB; use Gemini file URIs"))
  request <- liftIO (httpRequest cfg key payload)
  go emptyState (streamSsePayloads (streamHttpResponseBody request))
  where
    go state source = lift (S.next source) >>= \case
      Left () -> lift $ either (throwIO . LLMException) pure (finish state)
      Right (bytes, rest) -> do
        value <- lift $ either (throwIO . LLMException . T.pack) pure (A.eitherDecodeStrict' bytes)
        (next, output) <- lift $ either (throwIO . LLMException) pure (step state value)
        traverse_ S.yield output
        go next rest

-- | A step under construction, keyed by its stream index.
data StepAcc = StepAcc
  { object :: !A.Object
  , fragments :: ![Text] -- ^ reversed arguments_delta fragments
  , open :: !Bool
  }

data StreamState = StreamState
  { interactionId :: !(Maybe Text)
  , steps :: !(Map.Map Int StepAcc)
  , emitted :: ![Text] -- ^ reversed visible text already yielded
  , usage :: !(Maybe TokenUsage)
  , answer :: !(Maybe ChatAnswer)
  }

emptyState :: StreamState
emptyState = StreamState Nothing Map.empty [] Nothing Nothing

parse :: A.Parser a -> Either Text a
parse parser = first T.pack (A.parseEither (const parser) ())

-- | Apply one event; every yielded chunk is recorded for the completion check.
step :: StreamState -> A.Value -> Either Text (StreamState, [Text])
step state value = do
  (next, outputs) <- event state value
  pure (next{emitted = reverse outputs <> next.emitted}, outputs)

event :: StreamState -> A.Value -> Either Text (StreamState, [Text])
event state value = parse $ A.withObject "Gemini Interactions stream event" (\o -> do
  kind <- o A..: "event_type" :: A.Parser Text
  let live = when (isJust state.answer) (fail "Gemini Interactions event after interaction.completed")
  case kind of
    "error" -> do
      err <- o A..:? "error" :: A.Parser (Maybe A.Object)
      message <- maybe (pure Nothing) (A..:? "message") err :: A.Parser (Maybe Text)
      fail ("Gemini Interactions streaming error" <> maybe "" ((": " <>) . T.unpack) message)
    "interaction.created" -> do
      live
      when (isJust state.interactionId) (fail "Duplicate Gemini Interactions creation event")
      ident <- (A..: "id") =<< o A..: "interaction"
      when (T.null ident) (fail "Empty Gemini Interactions id")
      pure (state{interactionId = Just ident}, [])
    "interaction.status_update" -> do
      status <- o A..: "status"
      checkStatus status
      usage <- traverse parseUsage =<< o A..:? "usage"
      pure (state{usage = usage <|> state.usage}, [])
    "step.start" -> do
      live
      index <- o A..: "index"
      when (Map.member index state.steps) (fail "Duplicate Gemini Interactions step index")
      obj <- o A..: "step"
      stepType <- obj A..: "type" :: A.Parser Text
      unless (stepType `elem` ["model_output", "thought", "function_call"])
        (fail ("Unsupported Gemini Interactions step: " <> T.unpack stepType))
      visible <- if stepType == "model_output" then stepText obj else pure ""
      pure (state{steps = Map.insert index (StepAcc obj [] True) state.steps}, emit visible)
    "step.delta" -> do
      live
      (index, acc) <- openStep o
      delta <- o A..: "delta"
      deltaType <- delta A..: "type" :: A.Parser Text
      stepType <- acc.object A..: "type" :: A.Parser Text
      let expect t = unless (stepType == t) (fail ("Gemini Interactions " <> T.unpack deltaType <> " delta on " <> T.unpack stepType <> " step"))
          update acc' outputs = do
            usage <- traverse parseUsage =<< o A..:? "total_usage"
            pure (state{steps = Map.insert index acc' state.steps, usage = usage <|> state.usage}, outputs)
      case deltaType of
        "text" -> do
          expect "model_output"
          t <- delta A..: "text"
          content <- acc.object A..:? "content" A..!= []
          update acc{object = KM.insert "content" (A.toJSON (appendText t content)) acc.object} (emit t)
        "thought_summary" -> do
          expect "thought"
          item <- delta A..: "content" :: A.Parser A.Value
          summary <- acc.object A..:? "summary" A..!= []
          update acc{object = KM.insert "summary" (A.toJSON (summary <> [item])) acc.object} []
        "thought_signature" -> do
          signature <- delta A..: "signature" :: A.Parser Text
          update acc{object = KM.insert "signature" (A.String signature) acc.object} []
        "arguments_delta" -> do
          expect "function_call"
          fragment <- delta A..:? "arguments" A..!= ""
          update acc{fragments = fragment : acc.fragments} []
        "function_call" -> do
          expect "function_call"
          let fields = KM.filterWithKey (\k _ -> k `elem` ["id", "name", "arguments"]) delta
          update acc{object = KM.union fields acc.object} []
        _ -> fail ("Unsupported Gemini Interactions delta: " <> T.unpack deltaType)
    "step.stop" -> do
      live
      (index, acc) <- openStep o
      obj <- case acc.fragments of
        [] -> pure acc.object
        fragments -> do
          args <- either fail pure (A.eitherDecodeStrict' (TE.encodeUtf8 (T.concat (reverse fragments))))
          pure (KM.insert "arguments" args acc.object)
      _ <- stepCall (A.Object obj)
      pure (state{steps = Map.insert index (StepAcc obj [] False) state.steps}, [])
    "interaction.completed" -> do
      live
      interaction <- o A..: "interaction"
      ident <- interaction A..: "id"
      for_ state.interactionId $ \expected ->
        unless (ident == expected) (fail "Gemini Interactions id mismatch")
      status <- interaction A..: "status"
      checkStatus status
      unless (status `elem` ["completed", "requires_action"]) (fail ("Gemini Interactions did not complete: " <> T.unpack status))
      when (any (.open) state.steps) (fail "Gemini Interactions completed with an unfinished step")
      usage <- traverse parseUsage =<< interaction A..:? "usage"
      -- Streamed steps are authoritative; a snapshot is only used when no steps were streamed.
      snapshot <- interaction A..:? "steps" A..!= []
      let final = if Map.null state.steps then snapshot else map (A.Object . (.object)) (Map.elems state.steps)
      answer <- completedAnswer final (usage <|> state.usage)
      let visible = chatAnswerContent answer
          streamed = T.concat (reverse state.emitted)
      unless (streamed `T.isPrefixOf` visible) (fail "Gemini Interactions text differs from streamed deltas")
      let remaining = T.drop (T.length streamed) visible
      pure (state{answer = Just answer}, emit remaining)
    _ -> pure (state, [])) value
  where
    emit t = [t | not (T.null t)]
    openStep o = do
      index <- o A..: "index"
      case Map.lookup index state.steps of
        Just acc | acc.open -> pure (index, acc)
        _ -> fail "Gemini Interactions event for an unknown or stopped step"
    checkStatus :: Text -> A.Parser ()
    checkStatus status = when (status `elem` ["failed", "cancelled", "incomplete"])
      (fail ("Gemini Interactions " <> T.unpack status))

-- Append streamed text to the trailing text block, or start a new one.
appendText :: Text -> [A.Value] -> [A.Value]
appendText t content = case reverse content of
  A.Object block : rest
    | KM.lookup "type" block == Just (A.String "text")
    , Just (A.String old) <- KM.lookup "text" block ->
        reverse (A.Object (KM.insert "text" (A.String (old <> t)) block) : rest)
  _ -> content <> [textContent t]

stepText :: A.Object -> A.Parser Text
stepText o = do
  content <- o A..:? "content" A..!= []
  T.concat <$> traverse (A.withObject "Gemini Interactions content" $ \c -> do
    kind <- c A..: "type" :: A.Parser Text
    case kind of
      "text" -> c A..:? "text" A..!= ""
      _ -> fail ("Unsupported Gemini Interactions output content: " <> T.unpack kind)) content

completedAnswer :: [A.Value] -> Maybe TokenUsage -> A.Parser ChatAnswer
completedAnswer steps usage = do
  entries <- traverse (A.withObject "Gemini Interactions step" entry) steps
  let calls = mapMaybe snd entries
  unless (length (ordNub (map (.id) calls)) == length calls) (fail "Duplicate Gemini Interactions function call ids")
  pure $ withChatAnswerProviderState (ProviderState providerName steps) $
    withChatAnswerTokenUsage usage (chatAnswer (T.concat (map fst entries)) calls)
  where
    entry o = do
      kind <- o A..: "type" :: A.Parser Text
      case kind of
        "model_output" -> (, Nothing) <$> stepText o
        "thought" -> pure ("", Nothing)
        "function_call" -> stepCall (A.Object o) >>= \case
          Just (ident, name, args) -> pure ("", Just (ToolCall ident name (TE.decodeUtf8 (BL.toStrict (A.encode args)))))
          Nothing -> fail "Invalid Gemini Interactions function call"
        _ -> fail ("Unsupported Gemini Interactions step: " <> T.unpack kind)

parseUsage :: A.Value -> A.Parser TokenUsage
parseUsage = A.withObject "Gemini Interactions usage" $ \o -> do
  input <- o A..:? "total_input_tokens" A..!= 0
  toolUse <- o A..:? "total_tool_use_tokens" A..!= 0
  output <- o A..:? "total_output_tokens" A..!= 0
  thoughts <- o A..:? "total_thought_tokens" A..!= 0
  total <- o A..:? "total_tokens" A..!= (input + toolUse + output + thoughts)
  cached <- o A..:? "total_cached_tokens"
  pure (TokenUsage (input + toolUse) (output + thoughts) total cached)

finish :: StreamState -> Either Text ChatAnswer
finish state = maybe (Left "Incomplete Gemini Interactions stream: missing interaction.completed") Right state.answer

streamFromPayloads :: [A.Value] -> Either Text ([Text], ChatAnswer)
streamFromPayloads values = do
  (state, outputs) <- foldM (\(state, outputs) value -> do
    (next, output) <- step state value
    pure (next, outputs <> output)) (emptyState, []) values
  answer <- finish state
  pure (outputs, answer)

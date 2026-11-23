{-|
Module      : Bot.Chat.Adapter
Description : Adapter-level outgoing chat message delivery
Stability   : experimental
-}

module Bot.Chat.Adapter
  ( replyTo
  , sendMessage
  , streamReplyTo
  , streamMultipleRepliesTo
  )
where

import Bot.Core.Message (IncomingMessage(..), MessageId)
import Bot.Chat.Types
import qualified Bot.Effect.ChatDriver as ChatDriver
import Bot.Prelude hiding (state)
import qualified Data.Text.Foreign as TextForeign
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as TextBuilder
import qualified Streaming
import qualified Streaming.Prelude as S

-- | Reply to the chat containing the incoming message.
replyTo :: ChatDriver.ChatDriver :> es => IncomingMessage -> Text -> Eff es [Either Text MessageId]
replyTo message body = do
  policy <- ChatDriver.messageOutPolicy message
  let splitMessage = messageOutPolicySplit policy
      state = appendAnswer (nonEmptyMessageBody body) emptyMessageOutState
  (_, sent) <- sendTextChunks splitMessage message state (answerText state)
  pure sent

-- | Send to the same chat without creating a platform reply relation.
sendMessage :: ChatDriver.ChatDriver :> es => IncomingMessage -> Text -> Eff es [Either Text MessageId]
sendMessage message body = do
  policy <- ChatDriver.messageOutPolicy message
  let target = message{messageId = Nothing, replyToMessageId = Nothing}
      chunks = unfoldr (\pending -> if Text.null pending then Nothing else Just (messageOutPolicySplit policy pending)) (nonEmptyMessageBody body)
  concat <$> traverse (ChatDriver.sendReplyMessage target) chunks

streamReplyTo
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Stream (Of Text) (Eff es) r
  -> Stream (Of MessageOutResult) (Eff es) (MessageOutResult, r)
streamReplyTo message input = do
  policy <- lift (ChatDriver.messageOutPolicy message)
  (lastResult, result) <- streamOneReply message policy input
  pure (fromMaybe emptyMessageOutResult lastResult, result)

streamMultipleRepliesTo
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Stream (Stream (Of Text) (Eff es)) (Eff es) r
  -> Stream (Of MessageOutResult) (Eff es) (MessageOutResult, r)
streamMultipleRepliesTo message input = do
  policy <- lift (ChatDriver.messageOutPolicy message)
  go policy Nothing input
  where
    go policy lastResult segments = do
      inspected <- lift (Streaming.inspect segments)
      case inspected of
        Left result ->
          pure (fromMaybe emptyMessageOutResult lastResult, result)
        Right segment -> do
          (segmentResult, rest) <- streamOneReply message policy segment
          go policy (segmentResult <|> lastResult) rest

data MessageOutState = MessageOutState
  { answerBuilder :: !TextBuilder.Builder
  , sentOffset :: !Int
  , firstMessageId :: !(Maybe MessageId)
  , lastChunkMessageId :: !(Maybe MessageId)
  , lastEditOffset :: !Int
  , pendingCompletions :: ![MessageId]
  , lastEditedBody :: !Text
  }

emptyMessageOutState :: MessageOutState
emptyMessageOutState =
  MessageOutState
    { answerBuilder = mempty
    , sentOffset = 0
    , firstMessageId = Nothing
    , lastChunkMessageId = Nothing
    , lastEditOffset = 0
    , pendingCompletions = []
    , lastEditedBody = ""
    }

emptyMessageOutResult :: MessageOutResult
emptyMessageOutResult =
  MessageOutResult
    { responseId = Nothing
    , sentMessageResults = []
    , answer = ""
    }

messageOutResult :: MessageOutState -> [Either Text MessageId] -> MessageOutResult
messageOutResult state sentMessageResults =
  MessageOutResult
    { responseId = state.firstMessageId
    , sentMessageResults
    , answer = answerText state
    }

messageOutPolicySplit :: MessageOutPolicy -> Text -> (Text, Text)
messageOutPolicySplit = \case
  EditableMessage _ messageLimit ->
    Text.splitAt (max 1 messageLimit)
  EditableUtf8Message _ messageLimit ->
    splitUtf8Bytes (max 4 messageLimit)
  ChunkedMessage messageLimit ->
    Text.splitAt (max 1 messageLimit)

-- | Slice the existing UTF-8 storage without encoding, decoding, or copying.
-- takeWord8 rounds up at a code point boundary, so retreat at most three bytes.
splitUtf8Bytes :: Int -> Text -> (Text, Text)
splitUtf8Bytes limit body = go limit
  where
    go n =
      let prefix = TextForeign.takeWord8 (fromIntegral n) body
          bytes = TextForeign.lengthWord8 prefix
      in if bytes > limit
           then go (n - 1)
           else (prefix, TextForeign.dropWord8 (fromIntegral bytes) body)

streamOneReply
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> MessageOutPolicy
  -> Stream (Of Text) (Eff es) r
  -> Stream (Of MessageOutResult) (Eff es) (Maybe MessageOutResult, r)
streamOneReply message policy = case policy of
  EditableMessage editChunkChars _ -> editable editChunkChars
  EditableUtf8Message editChunkChars _ -> editable editChunkChars
  ChunkedMessage messageLimit ->
    streamReply
      (pushChunkedReplyChunk message messageLimit)
      (finishChunkedReply message messageLimit)
      emptyMessageOutState
      False
  where
    editable editChunkChars =
      streamReply
        (\state _ body -> updateEditableReply message editChunkChars (messageOutPolicySplit policy) False state body)
        (\state -> updateEditableReply message editChunkChars (messageOutPolicySplit policy) True state (answerText state))
        emptyMessageOutState
        False

streamReply
  :: ChatDriver.ChatDriver :> es
  => (MessageOutState -> Text -> Text -> Eff es (MessageOutState, [Either Text MessageId]))
  -> (MessageOutState -> Eff es (MessageOutState, [Either Text MessageId]))
  -> MessageOutState
  -> Bool
  -> Stream (Of Text) (Eff es) r
  -> Stream (Of MessageOutResult) (Eff es) (Maybe MessageOutResult, r)
streamReply push finish state hasChunks input = do
  next <- lift (S.next input)
  case next of
    Left result
      | hasChunks -> do
          (finished, sent) <- lift (finish state)
          let update = messageOutResult finished sent
          S.yield update
          pure (Just update, result)
      | otherwise ->
          pure (Nothing, result)
    Right (chunk, rest)
      | Text.null chunk ->
          streamReply push finish state hasChunks rest
    Right (chunk, rest) -> do
      let stateWithAnswer = appendAnswer chunk state
          body = answerText stateWithAnswer
      (updated, sent) <- lift (push stateWithAnswer chunk body)
      S.yield (messageOutResult updated sent)
      streamReply push finish updated True rest

updateEditableReply
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Int
  -> (Text -> (Text, Text))
  -> Bool
  -> MessageOutState
  -> Text
  -> Eff es (MessageOutState, [Either Text MessageId])
updateEditableReply message editChunkChars splitMessage finishing initial body = do
  (updated, sent) <- go initial (Text.drop initial.sentOffset body)
  -- ACP treats the first completion as the end of the prompt.
  when finishing $
    for_ (reverse updated.pendingCompletions) (ChatDriver.completeMessageEdit message)
  pure (updated, sent)
  where
    go state pending = do
      let (part, rest) = splitMessage pending
      case state.lastChunkMessageId of
        Just messageId | not (Text.null state.lastEditedBody) -> do
          edited <- if finishing || not (Text.null rest) || Text.length part - state.lastEditOffset >= editChunkChars
            then do
              updated <- editReplyIfChanged message state messageId part
              pure updated{lastEditOffset = Text.length part}
            else pure state
          advance edited messageId part rest
        _ -> do
          sent <- ChatDriver.sendStreamingReplyMessage (chunkTarget message state) part
          case sent of
            Left _ -> pure (state, [sent])
            Right messageId -> do
              let opened = (recordSentMessage state sent){lastEditedBody = part, lastEditOffset = Text.length part}
              (updated, later) <- advance opened messageId part rest
              pure (updated, sent : later)

    advance state messageId part rest
      | Text.null rest && not finishing = pure (state, [])
      | otherwise = do
          let closed = state{pendingCompletions = messageId : state.pendingCompletions}
          if Text.null rest
            then pure (closed, [])
            else go closed{sentOffset = state.sentOffset + Text.length part, lastEditedBody = "", lastEditOffset = 0} rest

editReplyIfChanged
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> MessageOutState
  -> MessageId
  -> Text
  -> Eff es MessageOutState
editReplyIfChanged message state messageId body
  | body == state.lastEditedBody =
      pure state
  | otherwise = do
      edited <- ChatDriver.editMessage message messageId body
      pure if edited then state{lastEditedBody = body} else state

pushChunkedReplyChunk
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Int
  -> MessageOutState
  -> Text
  -> Text
  -> Eff es (MessageOutState, [Either Text MessageId])
pushChunkedReplyChunk message messageLimit state _ _ =
  sendReadyChunks message messageLimit state

finishChunkedReply
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Int
  -> MessageOutState
  -> Eff es (MessageOutState, [Either Text MessageId])
finishChunkedReply message messageLimit state
  | Text.null pending =
      case state.firstMessageId of
        Just{} ->
          pure (state, [])
        Nothing -> do
          sent <- ChatDriver.sendReplyMessage message (nonEmptyMessageBody (answerText state))
          pure (recordSentMessages state sent, sent)
  | otherwise =
      sendTextChunks (Text.splitAt (max 1 messageLimit)) (chunkTarget message state) state pending
  where
    pending =
      Text.drop state.sentOffset (answerText state)

sendReadyChunks
  :: ChatDriver.ChatDriver :> es
  => IncomingMessage
  -> Int
  -> MessageOutState
  -> Eff es (MessageOutState, [Either Text MessageId])
sendReadyChunks message messageLimit state =
  sendChunksWhile
    (\pending -> Text.length pending >= messageLimit)
    (Text.splitAt (max 1 messageLimit))
    (chunkTarget message state)
    state
    (Text.drop state.sentOffset (answerText state))

sendTextChunks
  :: ChatDriver.ChatDriver :> es
  => (Text -> (Text, Text))
  -> IncomingMessage
  -> MessageOutState
  -> Text
  -> Eff es (MessageOutState, [Either Text MessageId])
sendTextChunks =
  sendChunksWhile (\pending -> Text.length pending > 0)

sendChunksWhile
  :: ChatDriver.ChatDriver :> es
  => (Text -> Bool)
  -> (Text -> (Text, Text))
  -> IncomingMessage
  -> MessageOutState
  -> Text
  -> Eff es (MessageOutState, [Either Text MessageId])
sendChunksWhile shouldSend splitMessage target state pending
  | shouldSend pending = do
      let (body, rest) = splitMessage pending
      sent <- ChatDriver.sendReplyMessage target body
      let stateAfterSend = (recordSentMessages state sent){sentOffset = state.sentOffset + Text.length body}
          nextTarget = chunkTarget target stateAfterSend
      (finished, later) <- sendChunksWhile shouldSend splitMessage nextTarget stateAfterSend rest
      pure (finished, sent <> later)
  | otherwise =
      pure (state, [])

recordSentMessage :: MessageOutState -> Either Text MessageId -> MessageOutState
recordSentMessage state = \case
  Left{} ->
    state
  Right messageId ->
    state
      { firstMessageId = state.firstMessageId <|> Just messageId
      , lastChunkMessageId = Just messageId
      }

recordSentMessages :: MessageOutState -> [Either Text MessageId] -> MessageOutState
recordSentMessages =
  foldl' recordSentMessage

appendAnswer :: Text -> MessageOutState -> MessageOutState
appendAnswer chunk state =
  state{answerBuilder = state.answerBuilder <> TextBuilder.fromText chunk}

answerText :: MessageOutState -> Text
answerText =
  builderText . (.answerBuilder)

builderText :: TextBuilder.Builder -> Text
builderText =
  LazyText.toStrict . TextBuilder.toLazyText

chunkTarget :: IncomingMessage -> MessageOutState -> IncomingMessage
chunkTarget message state =
  maybe message (\messageId -> message{messageId = Just messageId}) state.lastChunkMessageId

nonEmptyMessageBody :: Text -> Text
nonEmptyMessageBody body
  | Text.null body = "\x200B"
  | otherwise = body

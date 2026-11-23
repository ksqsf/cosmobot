{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-|
Module      : Bot.Effect.ChatDriver
Description : Unified chat capability facade
Stability   : experimental
-}

module Bot.Effect.ChatDriver
  ( -- * Effect
    ChatDriver (..)
  , OutgoingFile (..)
  , OutgoingFileKind (..)
  , ChatDriverHandler
  , sendReplyMessage
  , sendStreamingReplyMessage
  , replyAudio
  , uploadFile
  , uploadFileWithMetadata
  , editMessage
  , completeMessageEdit
  , publishActivity
  , addReaction
  , deleteMessage
  , banMember
  , messageOutPolicy
  , getMessageContent
  , getSenderMemberInfo
  , getMemberInfo
  , getUserAvatar
  , listGroupMembers
  , normalizeMediaRef
  , mentionUser
  , setMemberTitle
  , setTyping
  , setRunTyping
  , incomingMessages
  , runChatDriverWithHandler
  , chatDriverEffectHandler
  , runChatMappingReplies
  , runChatRecordingSelfMessages
  , runChatRecordingExtraMessages

  )
where

import Bot.Core.Message
import qualified Bot.Core.ReplyBody as ReplyBody
import Bot.Prelude
import qualified Bot.Chat.Driver.Types as Driver
import Bot.Chat.Types
import qualified Data.Aeson as Aeson

-- | Platform-independent chat operations used by handlers and tools.
data ChatDriver :: Effect where
  SendReplyMessage
    :: IncomingMessage
    -> Text
    -> ChatDriver m [Either Text MessageId]
  SendStreamingReplyMessage
    :: IncomingMessage
    -> Text
    -> ChatDriver m (Either Text MessageId)
  ReplyAudio
    :: IncomingMessage
    -> Text
    -> Maybe Text
    -> ChatDriver m (Either Text MessageId)
  UploadFile
    :: IncomingMessage
    -> FilePath
    -> Maybe Text
    -> Maybe OutgoingFile
    -> ChatDriver m (Either Text MessageId)
  EditMessage
    :: IncomingMessage
    -> MessageId
    -> Text
    -> ChatDriver m Bool
  CompleteMessageEdit
    :: IncomingMessage
    -> MessageId
    -> ChatDriver m Bool
  PublishActivity
    :: IncomingMessage
    -> Activity
    -> ChatDriver m ()
  AddReaction :: IncomingMessage -> MessageId -> Aeson.Value -> ChatDriver m (Either Text ())
  BanMember :: IncomingMessage -> Text -> ChatDriver m Bool
  DeleteMessage
    :: IncomingMessage
    -> MessageId
    -> ChatDriver m Bool
  MessageOutPolicy
    :: IncomingMessage
    -> ChatDriver m MessageOutPolicy
  GetMessageContent
    :: IncomingMessage
    -> MessageId
    -> ChatDriver m (Maybe ReferencedMessage)
  GetSenderMemberInfo
    :: IncomingMessage
    -> ChatDriver m (Maybe Aeson.Value)
  GetMemberInfo
    :: IncomingMessage
    -> Text
    -> ChatDriver m (Maybe Aeson.Value)
  GetUserAvatar
    :: IncomingMessage
    -> Text
    -> ChatDriver m (Maybe Aeson.Value)
  ListGroupMembers
    :: IncomingMessage
    -> ChatDriver m (Maybe Aeson.Value)
  NormalizeMediaRef
    :: IncomingMessage
    -> Text
    -> ChatDriver m Text
  MentionUser
    :: IncomingMessage
    -> Text
    -> Text
    -> ChatDriver m (Either Text MessageId)
  SetMemberTitle
    :: IncomingMessage
    -> Text
    -> Text
    -> ChatDriver m Bool
  SetRunTyping :: IncomingMessage -> Text -> Maybe Int -> ChatDriver m ()
  SetTyping
    :: IncomingMessage
    -> Int
    -> ChatDriver m ()
  IncomingMessages
    :: ChatDriver m (Stream (Of IncomingMessage) m ())

type instance DispatchOf ChatDriver = Dynamic

data OutgoingFile = OutgoingFile
  { file :: !MessageFile
  , kind :: !OutgoingFileKind
  }

data OutgoingFileKind = OutgoingImage | OutgoingAttachment
  deriving (Eq, Show)

type ChatDriverHandler es =
  EffectHandler ChatDriver es

sendReplyMessage :: ChatDriver :> es => IncomingMessage -> Text -> Eff es [Either Text MessageId]
sendReplyMessage message body =
  send (SendReplyMessage message body)

sendStreamingReplyMessage :: ChatDriver :> es => IncomingMessage -> Text -> Eff es (Either Text MessageId)
sendStreamingReplyMessage message body =
  send (SendStreamingReplyMessage message body)

-- | Send an audio reference to the chat containing the incoming message.
replyAudio :: ChatDriver :> es => IncomingMessage -> Text -> Maybe Text -> Eff es (Either Text MessageId)
replyAudio message audioRef caption =
  send (ReplyAudio message audioRef caption)

-- | Upload a local file to the chat containing the incoming message.
uploadFile :: ChatDriver :> es => IncomingMessage -> FilePath -> Maybe Text -> Eff es (Either Text MessageId)
uploadFile message path fileName =
  uploadFileWithMetadata message path fileName Nothing

uploadFileWithMetadata :: ChatDriver :> es => IncomingMessage -> FilePath -> Maybe Text -> Maybe OutgoingFile -> Eff es (Either Text MessageId)
uploadFileWithMetadata message path fileName outgoingFile =
  send (UploadFile message path fileName outgoingFile)

-- | Edit a previously sent message when the platform supports it.
editMessage :: ChatDriver :> es => IncomingMessage -> MessageId -> Text -> Eff es Bool
editMessage message messageId body =
  send (EditMessage message messageId body)

-- | Mark an editable streaming message complete without changing its content.
completeMessageEdit :: ChatDriver :> es => IncomingMessage -> MessageId -> Eff es Bool
completeMessageEdit message messageId =
  send (CompleteMessageEdit message messageId)

publishActivity :: ChatDriver :> es => IncomingMessage -> Activity -> Eff es ()
publishActivity message activity =
  send (PublishActivity message activity)

-- | Delete or recall a previously sent message when the platform supports it.
deleteMessage :: ChatDriver :> es => IncomingMessage -> MessageId -> Eff es Bool
deleteMessage message messageId =
  send (DeleteMessage message messageId)

-- | Permanently ban and remove a member from the current chat.
banMember :: ChatDriver :> es => IncomingMessage -> Text -> Eff es Bool
banMember message userId = send (BanMember message userId)

-- | Add a platform-native reaction in the current chat.
addReaction :: ChatDriver :> es => IncomingMessage -> MessageId -> Aeson.Value -> Eff es (Either Text ())
addReaction message messageId reaction =
  send (AddReaction message messageId reaction)

messageOutPolicy :: ChatDriver :> es => IncomingMessage -> Eff es MessageOutPolicy
messageOutPolicy message =
  send (MessageOutPolicy message)

-- | Fetch referenced content, retaining lookup failures for replies and LLM context.
getMessageContent :: ChatDriver :> es => IncomingMessage -> MessageId -> Eff es (Either Text ReferencedMessage)
getMessageContent message messageId =
  (maybe (Left "Could not read the replied message.") Right <$> send (GetMessageContent message messageId))
    `catchSync` \(SomeException err) -> pure (Left [i|Could not read the replied message: #{displayException err}|])

-- | Fetch member info for the sender of the current message.
getSenderMemberInfo :: ChatDriver :> es => IncomingMessage -> Eff es (Maybe Aeson.Value)
getSenderMemberInfo message =
  send (GetSenderMemberInfo message)

-- | Fetch member info for a user id in the current chat.
getMemberInfo :: ChatDriver :> es => IncomingMessage -> Text -> Eff es (Maybe Aeson.Value)
getMemberInfo message userId =
  send (GetMemberInfo message userId)

-- | Fetch avatar information for a platform user id.
getUserAvatar :: ChatDriver :> es => IncomingMessage -> Text -> Eff es (Maybe Aeson.Value)
getUserAvatar message userId =
  send (GetUserAvatar message userId)

-- | List group members when the platform exposes such an API.
listGroupMembers :: ChatDriver :> es => IncomingMessage -> Eff es (Maybe Aeson.Value)
listGroupMembers message =
  send (ListGroupMembers message)

normalizeMediaRef :: ChatDriver :> es => IncomingMessage -> Text -> Eff es Text
normalizeMediaRef message ref =
  send (NormalizeMediaRef message ref)

-- | Send a reply that mentions a platform user id.
mentionUser :: ChatDriver :> es => IncomingMessage -> Text -> Text -> Eff es (Either Text MessageId)
mentionUser message userId body =
  send (MentionUser message userId body)

-- | Set a platform-specific title for a group member when supported.
setMemberTitle :: ChatDriver :> es => IncomingMessage -> Text -> Text -> Eff es Bool
setMemberTitle message userId title =
  send (SetMemberTitle message userId title)

setRunTyping :: ChatDriver :> es => IncomingMessage -> Text -> Maybe Int -> Eff es ()
setRunTyping message runId timeout = send (SetRunTyping message runId timeout)

setTyping :: ChatDriver :> es => IncomingMessage -> Int -> Eff es ()
setTyping message timeout =
  send (SetTyping message timeout)

incomingMessages :: ChatDriver :> es => Stream (Of IncomingMessage) (Eff es) ()
incomingMessages = do
  stream <- lift (send IncomingMessages)
  stream

runChatDriverWithHandler
  :: ChatDriverHandler es
  -> Eff (ChatDriver : es) a
  -> Eff es a
runChatDriverWithHandler =
  interpret

chatDriverEffectHandler
  :: forall driver es.
     (Driver.ChatDriver driver, Driver.ChatDriverEffects driver es)
  => driver
  -> ChatDriverHandler es
chatDriverEffectHandler driver _ = \case
  SendReplyMessage message body ->
    Driver.sendReplyMessages driver message body
  SendStreamingReplyMessage message body ->
    Driver.sendStreamingReplyMessage driver message body
  ReplyAudio message audioRef caption ->
    Driver.replyAudio driver message audioRef caption
  UploadFile message path fileName _ ->
    Driver.uploadFile driver message path fileName
  EditMessage message messageId body ->
    Driver.editMessage driver message messageId body
  CompleteMessageEdit message messageId ->
    Driver.completeMessageEdit driver message messageId
  PublishActivity message activity ->
    Driver.publishActivity driver message activity
  AddReaction message messageId reaction ->
    Driver.addReaction driver message messageId reaction
  BanMember message userId ->
    Driver.banMember driver message userId
  DeleteMessage message messageId ->
    Driver.deleteMessage driver message messageId
  MessageOutPolicy message ->
    Driver.messageOutPolicy driver message
  GetMessageContent message messageId ->
    Driver.getMessageContent driver message messageId
  GetSenderMemberInfo message ->
    Driver.getSenderMemberInfo driver message
  GetMemberInfo message userId ->
    Driver.getMemberInfo driver message userId
  GetUserAvatar message userId ->
    Driver.getUserAvatar driver message userId
  ListGroupMembers message ->
    Driver.listGroupMembers driver message
  NormalizeMediaRef message ref ->
    Driver.normalizeMediaRefForMessage driver message ref
  MentionUser message userId body ->
    Driver.mentionUser driver message userId body
  SetMemberTitle message userId title ->
    Driver.setMemberTitle driver message userId title
  SetRunTyping message runId timeout ->
    Driver.setRunTyping driver message runId timeout
  SetTyping message timeout ->
    Driver.setTyping driver message timeout
  IncomingMessages ->
    pure (pure ())

-- | Locally rewrite ordinary reply bodies while all platform operations still
-- delegate to the outer 'Chat' interpreter.
runChatMappingReplies
  :: ChatDriver :> es
  => (Text -> Eff es (Either Text Text))
  -> Eff es a
  -> Eff es a
runChatMappingReplies rewrite =
  interpose $ \localEnv -> \case
    SendReplyMessage message body -> do
      rewrite body >>= \case
        Left err ->
          pure [Left err]
        Right rewritten ->
          passthrough localEnv (SendReplyMessage message rewritten)
    SendStreamingReplyMessage message body -> do
      rewrite body >>= \case
        Left err ->
          pure (Left err)
        Right rewritten ->
          passthrough localEnv (SendStreamingReplyMessage message rewritten)
    operation ->
      passthrough localEnv operation

-- | Locally override chat sending so self messages can be recorded while all
-- platform operations still delegate to the outer 'Chat' interpreter.
runChatRecordingSelfMessages
  :: ChatDriver :> es
  => (Maybe MessageId -> Text -> [MessageFile] -> Eff es ())
  -> Eff es a
  -> Eff es a
runChatRecordingSelfMessages recordSelf =
  interpose $ \localEnv -> \case
    operation@(SendReplyMessage _ body) -> do
      sent <- passthrough localEnv operation
      recordSelf (listToMaybe (rights sent)) body []
      pure sent
    operation@(SendStreamingReplyMessage _ body) -> do
      sent <- passthrough localEnv operation
      recordSelf (rightToMaybe sent) body []
      pure sent
    operation@(MentionUser _ _ body) -> do
      sent <- passthrough localEnv operation
      recordSelf (rightToMaybe sent) body []
      pure sent
    operation@(UploadFile _ _ _ (Just outgoingFile)) -> do
      sent <- passthrough localEnv operation
      let body = ReplyBody.imageDirective outgoingFile.file.ref <$ guard (outgoingFile.kind == OutgoingImage)
      recordSelf (rightToMaybe sent) (fromMaybe "" body) [outgoingFile.file]
      pure sent
    operation ->
      passthrough localEnv operation

runChatRecordingExtraMessages
  :: ChatDriver :> es
  => (Maybe MessageId -> Eff es ())
  -> Eff es a
  -> Eff es a
runChatRecordingExtraMessages record =
  interpose $ \localEnv -> \case
    operation@SendReplyMessage{} -> do
      results <- passthrough localEnv operation
      traverse_ (record . rightToMaybe) results
      pure results
    operation@SendStreamingReplyMessage{} -> do
      result <- passthrough localEnv operation
      record (rightToMaybe result)
      pure result
    operation@MentionUser{} -> do
      result <- passthrough localEnv operation
      record (rightToMaybe result)
      pure result
    operation@ReplyAudio{} -> do
      result <- passthrough localEnv operation
      record (rightToMaybe result)
      pure result
    operation@UploadFile{} -> do
      result <- passthrough localEnv operation
      record (rightToMaybe result)
      pure result
    operation ->
      passthrough localEnv operation

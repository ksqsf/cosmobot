module Main (main) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.Aeson.KeyMap as AesonKeyMap
import qualified Data.Aeson.Key as AesonKey
import qualified Bot.Chat.Driver.Discord as Discord
import qualified Bot.Chat.Driver.Discord.Protocol as DiscordProtocol
import qualified Bot.Chat.Driver.Matrix as Matrix
import qualified Bot.Chat.Driver.Matrix.Protocol as MatrixProtocol
import qualified Bot.Chat.Driver.QQ as QQ
import qualified Bot.Chat.Driver.QQ.Protocol as QQProtocol
import qualified Bot.Chat.Driver.Telegram as Telegram
import qualified Bot.Chat.Driver.Telegram.Protocol as TelegramProtocol
import qualified Bot.Chat.Driver.Telegram.Types as TelegramTypes
import qualified Network.HTTP.Client as Client
import qualified Network.HTTP.Client.MultipartFormData as Multipart
import qualified Bot.HTTP as HTTPTransport
import qualified Control.Retry as Retry
import qualified Bot.Effect.HTTP as HTTP
import qualified Control.Exception as Exception
import qualified System.Timeout as Timeout
import qualified Data.IORef as IORef
import qualified Network.HTTP.Req as Req
import qualified Network.HTTP.Types as HTTPTypes
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import qualified Bot.Plugin.Protocol as PluginProtocol
import qualified Bot.Chat.Transcript as ChatTranscript
import Bot.Core.Transcript (Transcript (..))
import qualified Bot.LLM.Types as LLM
import Bot.Core.Message
import Bot.Prelude
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Crypto.Cipher.AES as CryptoAES
import qualified Crypto.Cipher.Types as CryptoCipher
import qualified Crypto.Error as CryptoError
import qualified Crypto.Hash as CryptoHash
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.ByteString as StrictByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Base64.URL as Base64URL
import qualified Data.ByteArray as ByteArray
import qualified Data.ByteString.Char8 as ByteStringChar8
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Effectful.Concurrent.STM as STM
import Test.Tasty
import Test.Tasty.HUnit

testQqSendTimeout :: Assertion
testQqSendTimeout = do
  let request action fields = Aeson.object ["action" Aeson..= (action :: Text), "params" Aeson..= Aeson.object fields]
      params = ["group_id" Aeson..= (42 :: Int), "message" Aeson..= ("image" :: Text)]
  for_ ["send_group_msg", "send_private_msg", "send_msg"] \action ->
    QQProtocol.withSendTimeout (request action params)
      @?= request action (params <> ["timeout" Aeson..= (120000 :: Int)])
  let query = request "get_group_info" params
  QQProtocol.withSendTimeout query @?= query
  assertBool "outer wait leaves time for the NapCat response" (QQProtocol.qqActionTimeoutMicroseconds > 120000 * 1000)

testRoomTyping :: Assertion
testRoomTyping = do
  for_ [("a", "b"), ("b", "a")] \(firstRun, lastRun) -> do
    events <- IORef.newIORef []
    runEff . runConcurrent $ do
      rooms <- STM.atomically (STM.newTVar Map.empty)
      let update room run timeout = Matrix.updateRoomTyping rooms room run timeout
            (\millis -> liftIO $ IORef.modifyIORef' events (<> [(room, millis)]))
      update "room" "a" (Just 30)
      update "room" "b" (Just 30)
      update "room" "a" (Just 30)
      update "other" "a" (Just 30)
      update "room" firstRun Nothing
      update "other" "a" Nothing
      update "room" lastRun Nothing
      update "room" firstRun Nothing
      released <- STM.atomically (Map.null <$> STM.readTVar rooms)
      liftIO $ assertBool "finished rooms released" released
    IORef.readIORef events >>= (@?= [("room",30), ("room",30), ("room",30), ("other",30), ("other",0), ("room",0)])
  Aeson.toJSON (MatrixProtocol.SetTypingRequest 0) @?= Aeson.object ["typing" Aeson..= False]

main :: IO ()
main =
  defaultMain $
    testGroup "chat platforms"
      [ testCase "chat input preserves system prompt and image order" testChatTranscript
      , testCase "incoming timestamps normalize platform units and survive JSON" testIncomingTimestamps
      , testCase "QQ user message converts to incoming message" testQqUserMessageConvertsToIncomingMessage
      , testCase "QQ unsupported segments fall back to raw_message" testQqUnsupportedSegmentsUseRawMessage
      , testCase "QQ market face records its summary" testQqMarketFaceRecordsSummary
      , testCase "QQ group info exposes its display name" testQqGroupInfoDisplayName
      , testCase "QQ sends allow 120 seconds within the outer wait" testQqSendTimeout
      , testCase "Matrix clears typing when the last session in a room finishes" testRoomTyping
      , testCase "Matrix room state exposes its display name" testMatrixRoomDisplayName
      , testCase "Discord channel metadata exposes its display name" testDiscordChannelDisplayName
      , testCase "incoming message log is compact and multiline" testIncomingMessageLog
      , testCase "QQ replies over 500 characters use merged forwarding" testQqLongReplyUsesMergedForwarding
      , testCase "QQ invitation actions accept friend and group invites" testQqInvitationActions
      , testCase "QQ group join requests parse only group add requests" testQqGroupJoinRequests
      , testCase "QQ group join approval approves the add request flag" testQqGroupJoinApprovalAction
      , testCase "QQ member info recognizes group admins and owners" testQqMemberInfoIsGroupAdmin
      , testCase "QQ recall converts to a deleted incoming message" testQqRecallConvertsToDeletedMessage
      , testCase "incoming message JSON defaults missing files" testIncomingMessageJsonDefaultsMissingFiles
      , testCase "QQ superuser is also allowed sender" testQqSuperuserIsAlsoAllowedSender
      , testCase "QQ self message is ignored" testQqSelfMessageIsIgnored
      , testCase "QQ CQ mention string keeps mentioned user ids" testQqCQMentionStringKeepsMentionedUserIds
      , testCase "QQ reply strips its leading mention" testQqReplyStripsLeadingMention
      , testCase "QQ forwarded messages merge all node text" testQqForwardedMessagesMergeAllNodeText
      , testCase "QQ file segment becomes a message file" testQqFileSegmentBecomesMessageFile
      , testCase "QQ record segment becomes a message file" testQqRecordSegmentBecomesMessageFile
      , testCase "QQ video segment becomes a message file" testQqVideoSegmentBecomesMessageFile
      , testCase "QQ sends local file bytes as a base64 resource" testQqBase64FileRef
      , testCase "Telegram user message converts to incoming message" testTelegramUserMessageConvertsToIncomingMessage
      , testCase "Telegram manually selected quote survives parsing" testTelegramSelectedQuote
      , testCase "Telegram audio becomes a message file" testTelegramAudioBecomesMessageFile
      , testCase "Telegram video becomes a message file" testTelegramVideoBecomesMessageFile
      , testCase "Telegram sticker records its emoji" testTelegramStickerRecordsEmoji
      , testCase "Telegram superuser is also allowed private sender" testTelegramSuperuserIsAlsoAllowedPrivateSender
      , testCase "member bans use platform membership scopes and reject missing identities" testMemberBanRequests
      , testCase "Telegram guest bot caller survives JSON normalization" testTelegramGuestBot
      , testCase "Telegram bot message is ignored" testTelegramBotMessageIsIgnored
      , testCase "Telegram referenced message includes sender identity" testTelegramReferencedMessageIncludesSenderIdentity
      , testCase "Telegram rich messages use HTML, media, and structured replies" testTelegramRichMessageRequest
      , testCase "Telegram GIF uploads use animation and preserve reply metadata" testTelegramAnimationParts
      , testCase "Telegram rich-message edits keep HTML content" testTelegramRichMessageEditRequest
      , testCase "Telegram rich-message fallback is safe" testTelegramRichMessageFallback
      , testCase "Driver HTTP retries back off three times" testDriverHttpRetries
      , testCase "Telegram CommonMark renders rich HTML" testTelegramCommonMarkRendersRichHtml
      , testCase "Telegram display math spans paragraphs" testTelegramDisplayMathSpansParagraphs
      , testCase "Telegram CommonMark renders rich media blocks" testTelegramCommonMarkRendersRichMedia
      , testCase "Telegram ok false becomes TelegramException description" testTelegramOkFalseBecomesTelegramExceptionDescription
      , testCase "Telegram rate limits have bounded retries" testTelegramRateLimitRetries
      , testCase "Telegram polling propagates a permanent failure without retrying" testTelegramPollingPermanentFailure
      , testCase "Telegram poll retry runs outside the exception handler" testTelegramPollingRetryMasking
      , testCase "Telegram transport does not replay failed sends" testTelegramTransportNoRetries
      , testCase "Telegram errors retain metadata and redact credentials" testTelegramErrorMetadata
      , testCase "Matrix message converts to incoming message" testMatrixMessageConvertsToIncomingMessage
      , testCase "Matrix sticker includes its description and image" testMatrixStickerRecordsDescription
      , testCase "Matrix sync finds room invitations" testMatrixSyncFindsRoomInvitations
      , testCase "Matrix redaction converts to a deleted incoming message" testMatrixRedactionConvertsToDeletedMessage
      , testCase "Matrix direct room converts to private message" testMatrixDirectRoomConvertsToPrivateMessage
      , testCase "Matrix image message includes media URL" testMatrixImageMessageIncludesMediaUrl
      , testCase "Matrix encrypted image message includes media URL" testMatrixEncryptedImageMessageIncludesMediaUrl
      , testCase "Matrix referenced image without body includes media URL" testMatrixReferencedImageWithoutBodyIncludesMediaUrl
      , testCase "Matrix referenced message uses latest replacement" testMatrixReferencedMessageUsesLatestReplacement
      , testCase "Matrix file message includes a message file" testMatrixFileMessageIncludesMessageFile
      , testCase "Matrix audio message includes a message file" testMatrixAudioMessageIncludesMessageFile
      , testCase "Matrix video message includes a message file" testMatrixVideoMessageIncludesMessageFile
      , testCase "Matrix encrypted image bytes decrypt and verify ciphertext hash" testMatrixEncryptedImageBytesDecryptAndVerifyCiphertextHash
      , testCase "Matrix reply relation converts to reply message id" testMatrixReplyRelationConvertsToReplyMessageId
      , testCase "Matrix reply relation strips multiline fallback" testMatrixReplyRelationStripsMultilineFallback
      , testCase "Matrix reply relation strips emote fallback" testMatrixReplyRelationStripsEmoteFallback
      , testCase "Matrix reply relation preserves an ordinary leading quote" testMatrixReplyRelationPreservesOrdinaryLeadingQuote
      , testCase "Matrix quote without reply relation is preserved" testMatrixQuoteWithoutReplyRelationIsPreserved
      , testCase "Matrix edit event converts to incoming message" testMatrixEditEventConvertsToIncomingMessage
      , testCase "Matrix incomplete stream event is ignored" testMatrixIncompleteStreamEventIsIgnored
      , testCase "Matrix superuser is marked in digest" testMatrixSuperuserIsMarkedInDigest
      , testCase "Matrix bot mention uses mentions field only" testMatrixBotMentionUsesMentionsFieldOnly
      , testCase "Matrix Markdown renders custom HTML" testMatrixMarkdownRendersCustomHtml
      , testCase "Matrix Markdown renders user ids as mention links" testMatrixMarkdownRendersUserIdsAsMentionLinks
      , testCase "Discord message converts to incoming message" testDiscordMessageConvertsToIncomingMessage
      , testCase "Discord sticker records its name" testDiscordStickerRecordsName
      , testCase "Discord delete converts to a deleted incoming message" testDiscordDeleteConvertsToDeletedMessage
      , testCase "Discord self message is ignored" testDiscordSelfMessageIsIgnored
      , testCase "Discord superuser and bot mention are marked" testDiscordSuperuserAndBotMentionAreMarked
      , testCase "Discord CommonMark extensions render Discord Markdown" testDiscordCommonMarkExtensionsRenderDiscordMarkdown
      , testCase "Discord avatar value includes avatar URL" testDiscordAvatarValueIncludesAvatarUrl
      , testCase "Discord image context includes embeds and image links" testDiscordImageContextIncludesEmbedsAndImageLinks
      , testCase "Discord document attachment becomes a message file" testDiscordDocumentAttachmentBecomesMessageFile
      , testCase "Discord audio attachment becomes a message file" testDiscordAudioAttachmentBecomesMessageFile
      , testCase "Discord requested reconnect is not a connection failure" testDiscordRequestedReconnect
      ]

testDiscordRequestedReconnect :: Assertion
testDiscordRequestedReconnect =
  DiscordProtocol.classifyConnectionException (toException DiscordProtocol.DiscordReconnectRequest)
    @?= DiscordProtocol.ReconnectRequested

testQqUserMessageConvertsToIncomingMessage :: IO ()
testQqUserMessageConvertsToIncomingMessage = do
  let event = (qqMessageEvent 10001)
        { QQ.sender = Just (Aeson.object
            [ "nickname" Aeson..= ("Alice" :: Text)
            ])
        }
      incoming = QQ.eventToIncomingMessage event
  ((.platform) <$> incoming) @?= Just PlatformQQ
  ((.text) <$> incoming) @?= Just "hello"
  ((.senderUsername) <$> incoming) @?= Just Nothing
  ((.senderDisplayName) <$> incoming) @?= Just (Just "Alice")
  ((.senderGlobalDisplayName) <$> incoming) @?= Just (Just "Alice")
  ((.digest.botId) <$> incoming) @?= Just (Just "424242")

testQqMarketFaceRecordsSummary :: IO ()
testQqMarketFaceRecordsSummary = do
  let marketFace = Aeson.object
        [ "type" Aeson..= ("mface" :: Text)
        , "data" Aeson..= Aeson.object ["summary" Aeson..= ("拍拍" :: Text)]
        ]
      event = qqMessageEventWithMessage 10001 (Aeson.toJSON [marketFace])
      incoming = QQ.eventToIncomingMessage event
  ((.text) <$> incoming) @?= Just "[sticker: 拍拍]"

testQqUnsupportedSegmentsUseRawMessage :: Assertion
testQqUnsupportedSegmentsUseRawMessage = do
  let segment type_ = Aeson.object
        [ "type" Aeson..= (type_ :: Text)
        , "data" Aeson..= Aeson.object ["data" Aeson..= ("card payload" :: Text)]
        ]
      raw = "original raw message"
      render segments = (.text) <$> QQ.eventToIncomingMessage
        ((qqMessageEventWithMessage 10001 (Aeson.toJSON segments)){QQ.rawMessage = Just raw})
      reply = Aeson.object
        [ "type" Aeson..= ("reply" :: Text)
        , "data" Aeson..= Aeson.object ["id" Aeson..= (80000 :: Integer)]
        ]
      mention = Aeson.object
        [ "type" Aeson..= ("at" :: Text)
        , "data" Aeson..= Aeson.object ["qq" Aeson..= (123456 :: Integer)]
        ]
  for_ ["json", "xml", "future-segment"] $ \type_ -> do
    let card = segment type_
    render [card] @?= Just raw
    render [textSegment "before", card, textSegment "after"] @?= Just raw
    render [reply, mention, card] @?= Just raw
    QQ.forwardedMessagesText (Aeson.toJSON
      [ Aeson.object
          [ "message" Aeson..= [textSegment "before", card]
          , "raw_message" Aeson..= raw
          ]
      ]) @?= raw
  render [textSegment "parsed"] @?= Just "parsed"
  for_ ["image", "file", "record", "video", "reply", "forward", "node"] $ \type_ -> do
    render [segment type_] @?= Just ""
    render [textSegment "caption", segment type_] @?= Just "caption"

testQqGroupInfoDisplayName :: Assertion
testQqGroupInfoDisplayName =
  QQ.groupInfoDisplayName (Aeson.object ["group_name" Aeson..= ("Cosmobot users" :: Text)])
    @?= Just "Cosmobot users"

testMatrixRoomDisplayName :: Assertion
testMatrixRoomDisplayName =
  Aeson.fromJSON (Aeson.object ["name" Aeson..= ("Cosmobot room" :: Text)])
    @?= Aeson.Success (MatrixProtocol.MatrixRoomName "Cosmobot room")

testDiscordChannelDisplayName :: Assertion
testDiscordChannelDisplayName = do
  DiscordProtocol.discordChannelDisplayName (Aeson.object ["name" Aeson..= ("general" :: Text)])
    @?= Just "general"
  DiscordProtocol.discordChannelDisplayName (Aeson.object
    [ "name" Aeson..= Aeson.Null
    , "recipients" Aeson..= [Aeson.object ["global_name" Aeson..= ("Alice" :: Text), "username" Aeson..= ("alice" :: Text)]]
    ]) @?= Just "Alice"
testIncomingMessageLog :: IO ()
testIncomingMessageLog = do
  let message = fromMaybe (error "expected QQ message") (QQ.eventToIncomingMessage (qqMessageEvent 10001))
      rendered = incomingMessageLog message
  length (Text.lines rendered) @?= 6
  assertBool "raw event must not be logged" (not ("raw=" `Text.isInfixOf` rendered))

testQqLongReplyUsesMergedForwarding :: IO ()
testQqLongReplyUsesMergedForwarding = do
  let message = fromMaybe (error "expected QQ message") (QQ.eventToIncomingMessage (qqMessageEvent 10001))
      actionFor text = fst <$> QQ.replyAction (Just qqBotUserId) message text [textSegment text]
      longText = Text.replicate 2001 "x"
      image = imageSegment "https://example.test/image.png"
      node content = Aeson.object
        [ "type" Aeson..= ("node" :: Text)
        , "data" Aeson..= Aeson.object
            [ "user_id" Aeson..= qqBotUserId
            , "nickname" Aeson..= ("Cosmobot" :: Text)
            , "content" Aeson..= content
            ]
        ]
  actionFor (Text.replicate 500 "x") @?= Right "send_group_msg"
  actionFor (Text.replicate 501 "x") @?= Right "send_group_forward_msg"
  QQ.replyAction (Just qqBotUserId) message longText [textSegment longText, image]
    @?= Right
      ( "send_group_forward_msg"
      , Aeson.object
          [ "action" Aeson..= ("send_group_forward_msg" :: Text)
          , "params" Aeson..= Aeson.object
              [ "group_id" Aeson..= (90001 :: Integer)
              , "messages" Aeson..=
                  [ node [textSegment (Text.replicate 2000 "x")]
                  , node [textSegment "x"]
                  , node [image]
                  ]
              , "news" Aeson..=
                  [ Aeson.object
                      [ "text" Aeson..= ("Cosmobot: " <> Text.replicate 100 "x")
                      ]
                  ]
              ]
          ]
      )

testQqInvitationActions :: IO ()
testQqInvitationActions = do
  QQ.invitationAction (qqRequestEvent "friend" Nothing) @?= Just (qqInvitationAction "set_friend_add_request" Nothing)
  QQ.invitationAction (qqRequestEvent "group" (Just "invite")) @?= Just (qqInvitationAction "set_group_add_request" (Just "invite"))
  QQ.invitationAction (qqRequestEvent "group" (Just "add")) @?= Nothing

testQqGroupJoinRequests :: IO ()
testQqGroupJoinRequests = do
  let expected = QQ.GroupJoinRequest{groupId = 90001, userId = 10002, flag = "join-flag"}
  QQ.groupJoinRequest (qqJoinRequestEvent "request" "group" "add" joinRequestFields) @?= Just expected
  -- Invitations of the bot belong to invitationAction, not to join approval.
  QQ.groupJoinRequest (qqJoinRequestEvent "request" "group" "invite" joinRequestFields) @?= Nothing
  QQ.invitationAction (qqJoinRequestEvent "request" "group" "add" joinRequestFields) @?= Nothing
  QQ.groupJoinRequest (qqJoinRequestEvent "request" "friend" "add" joinRequestFields) @?= Nothing
  QQ.groupJoinRequest (qqJoinRequestEvent "notice" "group" "add" joinRequestFields) @?= Nothing
  for_ ["group_id", "user_id", "flag"] \missing ->
    QQ.groupJoinRequest
      (qqJoinRequestEvent "request" "group" "add" (filter ((/= missing) . fst) joinRequestFields))
      @?= Nothing
  where
    joinRequestFields =
      [ ("group_id", Aeson.Number 90001)
      , ("user_id", Aeson.Number 10002)
      , ("flag", Aeson.String "join-flag")
      ]

testQqGroupJoinApprovalAction :: IO ()
testQqGroupJoinApprovalAction =
  QQ.groupJoinApprovalAction QQ.GroupJoinRequest{groupId = 90001, userId = 10002, flag = "join-flag"}
    @?= Aeson.object
      [ "action" Aeson..= ("set_group_add_request" :: Text)
      , "params" Aeson..= Aeson.object
          [ "flag" Aeson..= ("join-flag" :: Text)
          , "sub_type" Aeson..= ("add" :: Text)
          , "approve" Aeson..= True
          ]
      ]

testQqMemberInfoIsGroupAdmin :: IO ()
testQqMemberInfoIsGroupAdmin = do
  for_ [("owner", True), ("admin", True), ("member", False), ("", False), ("Admin", False)] \(role, expected) ->
    QQ.memberInfoIsGroupAdmin (Aeson.object ["user_id" Aeson..= qqBotUserId, "role" Aeson..= (role :: Text)])
      @?= expected
  QQ.memberInfoIsGroupAdmin (Aeson.object ["user_id" Aeson..= qqBotUserId]) @?= False
  QQ.memberInfoIsGroupAdmin (Aeson.object ["role" Aeson..= Aeson.Null]) @?= False
  QQ.memberInfoIsGroupAdmin (Aeson.String "admin") @?= False

testQqRecallConvertsToDeletedMessage :: IO ()
testQqRecallConvertsToDeletedMessage = do
  let original = qqMessageEvent 10001
      recall = original
        { QQ.postType = "notice"
        , QQ.rawEvent = Aeson.object
            [ "post_type" Aeson..= ("notice" :: Text)
            , "notice_type" Aeson..= ("group_recall" :: Text)
            ]
        }
      incoming = fromMaybe (error "expected QQ recall") (QQ.eventToIncomingMessage recall)
  incoming.eventKind @?= IncomingMessageDeleted
  incoming.messageId @?= Just (integerMessageId 80001)
  incoming.chatId @?= Just "90001"

testIncomingMessageJsonDefaultsMissingFiles :: IO ()
testIncomingMessageJsonDefaultsMissingFiles = do
  let message = fromMaybe (error "expected QQ message") (QQ.eventToIncomingMessage (qqMessageEvent 10001))
      legacyJson = case Aeson.toJSON message of
        Aeson.Object fields -> Aeson.Object (AesonKeyMap.delete "timestamp" (AesonKeyMap.delete "eventKind" (AesonKeyMap.delete "files" fields)))
        _ -> error "expected message object"
  case Aeson.fromJSON legacyJson of
    Aeson.Success (decoded :: IncomingMessage) -> do
      decoded.timestamp @?= Nothing
      decoded.files @?= []
      decoded.eventKind @?= IncomingMessageCreated
    Aeson.Error err -> assertFailure err

testQqFileSegmentBecomesMessageFile :: IO ()
testQqFileSegmentBecomesMessageFile = do
  let original :: QQ.Event
      original = qqMessageEvent 10001
      fileMessage = Just (Aeson.toJSON
            [ Aeson.object
                [ "type" Aeson..= ("file" :: Text)
                , "data" Aeson..= Aeson.object
                    [ "file" Aeson..= ("notes.txt" :: Text)
                    , "file_id" Aeson..= ("file-123" :: Text)
                    ]
                ]
            ])
      event = QQ.Event
        { QQ.time = original.time
        , QQ.selfId = original.selfId
        , QQ.postType = original.postType
        , QQ.messageType = original.messageType
        , QQ.subType = original.subType
        , QQ.messageId = original.messageId
        , QQ.userId = original.userId
        , QQ.groupId = original.groupId
        , QQ.message = fileMessage
        , QQ.rawMessage = original.rawMessage
        , QQ.sender = original.sender
        , QQ.rawEvent = original.rawEvent
        }
      incoming = QQ.eventToIncomingMessage event
  ((.files) <$> incoming) @?= Just [MessageFile{name = "notes.txt", ref = "qq-file:file-123"}]

testQqBase64FileRef :: IO ()
testQqBase64FileRef =
  QQ.base64FileRef "cosmobot" @?= "base64://Y29zbW9ib3Q="

testQqRecordSegmentBecomesMessageFile :: IO ()
testQqRecordSegmentBecomesMessageFile = do
  let original = qqMessageEvent 10001
      event = QQ.Event
        { QQ.time = original.time
        , QQ.selfId = original.selfId
        , QQ.postType = original.postType
        , QQ.messageType = original.messageType
        , QQ.subType = original.subType
        , QQ.messageId = original.messageId
        , QQ.userId = original.userId
        , QQ.groupId = original.groupId
        , QQ.message = Just (Aeson.toJSON
            [ Aeson.object
                [ "type" Aeson..= ("record" :: Text)
                , "data" Aeson..= Aeson.object ["file" Aeson..= ("https://example.test/voice.ogg" :: Text)]
                ]
            ])
        , QQ.rawMessage = original.rawMessage
        , QQ.sender = original.sender
        , QQ.rawEvent = original.rawEvent
        }
  ((.files) <$> QQ.eventToIncomingMessage event)
    @?= Just [MessageFile{name = "audio", ref = "https://example.test/voice.ogg"}]

testQqVideoSegmentBecomesMessageFile :: IO ()
testQqVideoSegmentBecomesMessageFile = do
  let original :: QQ.Event
      original = qqMessageEvent 10001
      event = QQ.Event
        { QQ.time = original.time
        , QQ.selfId = original.selfId
        , QQ.postType = original.postType
        , QQ.messageType = original.messageType
        , QQ.subType = original.subType
        , QQ.messageId = original.messageId
        , QQ.userId = original.userId
        , QQ.groupId = original.groupId
        , QQ.message = Just (Aeson.toJSON
            [ Aeson.object
                [ "type" Aeson..= ("video" :: Text)
                , "data" Aeson..= Aeson.object ["file" Aeson..= ("https://example.test/clip.mp4" :: Text)]
                ]
            ])
        , QQ.rawMessage = original.rawMessage
        , QQ.sender = original.sender
        , QQ.rawEvent = original.rawEvent
        }
  ((.files) <$> QQ.eventToIncomingMessage event)
    @?= Just [MessageFile{name = "video", ref = "https://example.test/clip.mp4"}]

testQqSuperuserIsAlsoAllowedSender :: IO ()
testQqSuperuserIsAlsoAllowedSender = do
  let cfg = QQ.Config
        { QQ.host = ""
        , QQ.port = 0
        , QQ.path = ""
        , QQ.token = Nothing
        , QQ.botQQ = Nothing
        , QQ.allowedGroups = []
        , QQ.allowedUsers = []
        , QQ.superusers = [10001]
        , QQ.autoAcceptJoinRequests = False
        }
      incoming = fromMaybe (error "expected incoming QQ message") $
        QQ.eventToIncomingMessageWith cfg (qqMessageEvent 10001)
  incoming.digest.senderIsAllowed @?= True
  incoming.digest.senderIsSuperuser @?= True

testQqSelfMessageIsIgnored :: IO ()
testQqSelfMessageIsIgnored =
  assertBool
    "QQ messages sent by the bot itself are ignored"
    (isNothing (QQ.eventToIncomingMessage (qqMessageEvent qqBotUserId)))

testQqCQMentionStringKeepsMentionedUserIds :: IO ()
testQqCQMentionStringKeepsMentionedUserIds = do
  let cfg = QQ.Config
        { QQ.host = ""
        , QQ.port = 0
        , QQ.path = ""
        , QQ.token = Nothing
        , QQ.botQQ = Just qqBotUserId
        , QQ.allowedGroups = []
        , QQ.allowedUsers = []
        , QQ.superusers = []
        , QQ.autoAcceptJoinRequests = False
        }
      event = (qqMessageEvent 10001)
        { QQ.message = Just (Aeson.String "[CQ:at,qq=123456] hi [CQ:at,qq=424242]")
        , QQ.rawMessage = Just "[CQ:at,qq=123456] hi [CQ:at,qq=424242]"
        }
      incoming = fromMaybe (error "expected incoming QQ message") $
        QQ.eventToIncomingMessageWith cfg event
  incoming.mentions @?= ["123456", show qqBotUserId]
  incoming.text @?= "@123456 hi @424242"
  incoming.digest.mentionsBot @?= True

testQqReplyStripsLeadingMention :: IO ()
testQqReplyStripsLeadingMention = do
  let arrayMessage = Aeson.toJSON
        [ Aeson.object
            [ "type" Aeson..= ("reply" :: Text)
            , "data" Aeson..= Aeson.object ["id" Aeson..= (80000 :: Integer)]
            ]
        , Aeson.object
            [ "type" Aeson..= ("at" :: Text)
            , "data" Aeson..= Aeson.object ["qq" Aeson..= (123456 :: Integer)]
            ]
        , textSegment " hello"
        ]
  ((.text) <$> QQ.eventToIncomingMessage (qqEvent arrayMessage)) @?= Just "hello"
  ((.text) <$> QQ.eventToIncomingMessage (qqEvent (Aeson.String "[CQ:reply,id=80000][CQ:at,qq=123456] hello"))) @?= Just "hello"
  where
    qqEvent message =
      case Aeson.fromJSON (Aeson.object
        [ "post_type" Aeson..= ("message" :: Text)
        , "message" Aeson..= message
        ]) of
        Aeson.Success event -> event
        Aeson.Error err -> error (toText err)

testQqForwardedMessagesMergeAllNodeText :: IO ()
testQqForwardedMessagesMergeAllNodeText =
  QQ.forwardedMessagesText forwardedMessages @?= Text.intercalate "\n"
    [ "Alice (QQ: 10001):"
    , "<cosmobot:forwarded_msg>"
    , "Bob (QQ: 10002):"
    , "nested"
    , "[image]"
    , "</cosmobot:forwarded_msg>"
    , "Carol (QQ: 10003):"
    , "second"
    , "[file: notes.txt]"
    , "third"
    ]
  where
    forwardedMessages = Aeson.object
      [ "message" Aeson..=
          [ Aeson.object
              [ "type" Aeson..= ("node" :: Text)
              , "raw_message" Aeson..= ("[CQ:forward,id=nested-forward,content=&#91;object Object&#93;]" :: Text)
              , "data" Aeson..= Aeson.object
                  [ "nickname" Aeson..= ("Alice" :: Text)
                  , "user_id" Aeson..= ("10001" :: Text)
                  , "content" Aeson..=
                      [ Aeson.object
                          [ "type" Aeson..= ("forward" :: Text)
                          , "data" Aeson..= Aeson.object
                              [ "id" Aeson..= ("nested-forward" :: Text)
                              , "content" Aeson..=
                                  [ Aeson.object
                                      [ "type" Aeson..= ("node" :: Text)
                                      , "data" Aeson..= Aeson.object
                                          [ "name" Aeson..= ("Bob" :: Text)
                                          , "uin" Aeson..= (10002 :: Integer)
                                          , "content" Aeson..=
                                              [ textSegment "nested"
                                              , imageSegment "https://example.test/ignored.png"
                                              ]
                                          ]
                                      ]
                                  ]
                              ]
                          ]
                      ]
                  ]
              ]
          , Aeson.object
              [ "sender" Aeson..= Aeson.object
                  [ "nickname" Aeson..= ("Carol" :: Text)
                  , "user_id" Aeson..= ("10003" :: Text)
                  ]
              , "content" Aeson..=
                  [ textSegment "second"
                  , Aeson.object
                      [ "type" Aeson..= ("file" :: Text)
                      , "data" Aeson..= Aeson.object
                          [ "name" Aeson..= ("notes.txt" :: Text)
                          , "file" Aeson..= ("notes.txt" :: Text)
                          ]
                      ]
                  ]
              ]
          , Aeson.object
              [ "raw_message" Aeson..= ("third" :: Text)
              ]
          ]
      ]

testTelegramUserMessageConvertsToIncomingMessage :: IO ()
testTelegramUserMessageConvertsToIncomingMessage = do
  let incoming = Telegram.updateToIncomingMessage (telegramUpdate False)
  ((.platform) <$> incoming) @?= Just PlatformTelegram
  ((.text) <$> incoming) @?= Just "hello"

testTelegramSelectedQuote :: IO ()
testTelegramSelectedQuote = do
  for_ [Just True, Just False, Nothing] \manual -> do
    let value = Aeson.object
          [ "message_id" Aeson..= (42 :: Int)
          , "chat" Aeson..= telegramChat
          , "from" Aeson..= telegramUser False
          , "text" Aeson..= ("explain" :: Text)
          , "reply_to_message" Aeson..= telegramMessage False
          , "quote" Aeson..= Aeson.object
              [ "text" Aeson..= ("selected text" :: Text)
              , "position" Aeson..= (0 :: Int)
              , "is_manual" Aeson..= manual
              ]
          ]
    case Aeson.fromJSON value of
      Aeson.Error err -> assertFailure err
      Aeson.Success message -> do
        let incoming = Telegram.updateToIncomingMessage (telegramUpdateWithMessage message)
        (incoming >>= (.replyQuote)) @?= if manual == Just True then Just "selected text" else Nothing
        (incoming >>= (.replyToMessageId)) @?= Just (integerMessageId (telegramMessage False).messageId)
  (Telegram.updateToIncomingMessage (telegramUpdate False) >>= (.replyQuote)) @?= Nothing

testTelegramAudioBecomesMessageFile :: IO ()
testTelegramAudioBecomesMessageFile = do
  let audio = Telegram.TelegramMedia
        { Telegram.fileId = "audio-file-id"
        , Telegram.fileUniqueId = "audio-unique-id"
        , Telegram.fileName = Just "song.mp3"
        , Telegram.mimeType = Just "audio/mpeg"
        }
      incoming = Telegram.updateToIncomingMessage (telegramUpdateWithMessage (telegramMessage False){Telegram.audio = Just audio})
  ((.files) <$> incoming) @?= Just [MessageFile{name = "song.mp3", ref = "audio-file-id"}]

testTelegramVideoBecomesMessageFile :: IO ()
testTelegramVideoBecomesMessageFile = do
  let video = Telegram.TelegramMedia
        { Telegram.fileId = "video-file-id"
        , Telegram.fileUniqueId = "video-unique-id"
        , Telegram.fileName = Just "clip.mp4"
        , Telegram.mimeType = Just "video/mp4"
        }
      incoming = Telegram.updateToIncomingMessage (telegramUpdateWithMessage (telegramMessage False){Telegram.video = Just video})
  ((.files) <$> incoming) @?= Just [MessageFile{name = "clip.mp4", ref = "video-file-id"}]

testTelegramStickerRecordsEmoji :: IO ()
testTelegramStickerRecordsEmoji = do
  let sticker = Telegram.Sticker{Telegram.emoji = Just "👍"}
      incoming = Telegram.updateToIncomingMessage
        (telegramUpdateWithMessage (telegramMessage False){Telegram.text = Nothing, Telegram.sticker = Just sticker})
  ((.text) <$> incoming) @?= Just "[sticker: 👍]"

testTelegramSuperuserIsAlsoAllowedPrivateSender :: IO ()
testTelegramSuperuserIsAlsoAllowedPrivateSender = do
  let cfg = Telegram.Config
        { Telegram.botToken = ""
        , Telegram.botIds = []
        , Telegram.botUsernames = []
        , Telegram.allowedChatIds = []
        , Telegram.allowedChatAliases = []
        , Telegram.superusers = ["alice"]
        }
      incoming = fromMaybe (error "expected incoming Telegram message") $
        Telegram.updateToIncomingMessageWith cfg (telegramUpdateWithMessage privateTelegramMessage)
  incoming.digest.senderIsAllowed @?= True
  incoming.digest.senderIsSuperuser @?= True

testTelegramBotMessageIsIgnored :: IO ()
testTelegramBotMessageIsIgnored =
  assertBool
    "Telegram bot messages are ignored"
    (isNothing (Telegram.updateToIncomingMessage (telegramUpdate True)))

testTelegramReferencedMessageIncludesSenderIdentity :: IO ()
testTelegramReferencedMessageIncludesSenderIdentity = do
  let referencedSender = Telegram.User
        { Telegram.id = 10001
        , Telegram.isBot = False
        , Telegram.firstName = "Bob"
        , Telegram.lastName = Just "Smith"
        , Telegram.username = Just "bob"
        }
  let referenced = (telegramMessage False)
        { Telegram.messageId = 70001
        , Telegram.from = Just referencedSender
        , Telegram.text = Just "quoted"
        }
      messageWithReply = (telegramMessage False){Telegram.replyToMessage = Just referenced}
      incoming = fromMaybe (error "expected incoming Telegram message") $
        Telegram.updateToIncomingMessage (telegramUpdateWithMessage messageWithReply)
      rawMessage :: Telegram.Message
      rawMessage = case Aeson.fromJSON incoming.raw of
        Aeson.Success message -> message
        Aeson.Error err -> error (toText err)
      fetched = rawMessage.replyToMessage
  ((\user -> Text.unwords [user.firstName, fromMaybe "" user.lastName]) <$> (fetched >>= (.from))) @?= Just "Bob Smith"
  ((\user -> maybe (Text.pack (show user.id :: String)) ("@" <>) user.username) <$> (fetched >>= (.from))) @?= Just "@bob"
  (fetched >>= (.text)) @?= Just "quoted"

testTelegramAnimationParts :: IO ()
testTelegramAnimationParts = do
  let request = Telegram.SendPhotoRequest
        { Telegram.chatId = 42
        , Telegram.messageThreadId = Just 7
        , Telegram.photo = "media:gif"
        , Telegram.caption = Just "loop"
        , Telegram.parseMode = Nothing
        , Telegram.captionEntities = Nothing
        , Telegram.disableNotification = Nothing
        , Telegram.replyToMessageId = Just 123
        }
      parts = TelegramProtocol.sendAnimationParts request "/tmp/generated.gif" (Just "llm-image.gif")
  map Multipart.partName parts @?= ["chat_id", "animation", "message_thread_id", "caption", "reply_to_message_id"]
  map Multipart.partFilename parts @?= [Nothing, Just "llm-image.gif", Nothing, Nothing, Nothing]

testTelegramRichMessageRequest :: IO ()
testTelegramRichMessageRequest =
  Aeson.toJSON
    Telegram.SendRichMessageRequest
      { Telegram.chatId = 42
      , Telegram.messageThreadId = Nothing
      , Telegram.richMessage = Telegram.InputRichMessage
          { Telegram.html = "<h1>Heading</h1>"
          , Telegram.media = Just
              [ Telegram.InputRichMessageMedia
                  { Telegram.id = "media-1"
                  , Telegram.media = Telegram.InputRichMedia
                      { Telegram.type_ = "photo"
                      , Telegram.media = "attach://rich-media-1"
                      }
                  }
              ]
          }
      , Telegram.disableNotification = Nothing
      , Telegram.replyParameters = Just (Telegram.ReplyParameters 7)
      }
    @?= Aeson.object
      [ "chat_id" Aeson..= (42 :: Integer)
      , "rich_message" Aeson..= Aeson.object
          [ "html" Aeson..= ("<h1>Heading</h1>" :: Text)
          , "media" Aeson..=
              [ Aeson.object
                  [ "id" Aeson..= ("media-1" :: Text)
                  , "media" Aeson..= Aeson.object
                      [ "type" Aeson..= ("photo" :: Text)
                      , "media" Aeson..= ("attach://rich-media-1" :: Text)
                      ]
                  ]
              ]
          ]
      , "reply_parameters" Aeson..= Aeson.object
          [ "message_id" Aeson..= (7 :: Integer)
          ]
      ]

testTelegramRichMessageEditRequest :: IO ()
testTelegramRichMessageEditRequest =
  Aeson.toJSON
    Telegram.EditMessageTextRequest
      { Telegram.chatId = 42
      , Telegram.messageId = 8
      , Telegram.richMessage = Telegram.InputRichMessage
          { Telegram.html = "<p><strong>updated</strong></p>"
          , Telegram.media = Nothing
          }
      }
    @?= Aeson.object
      [ "chat_id" Aeson..= (42 :: Integer)
      , "message_id" Aeson..= (8 :: Integer)
      , "rich_message" Aeson..= Aeson.object
          [ "html" Aeson..= ("<p><strong>updated</strong></p>" :: Text)
          ]
      ]

testDriverHttpRetries :: IO ()
testDriverHttpRetries = do
  let config = HTTPTransport.retryHttpConfig
      policy = Req.httpConfigRetryPolicy config
      status n = Retry.defaultRetryStatus{Retry.rsIterNumber = n}
      fastConfig = config
        { Req.httpConfigRetryPolicy = Retry.RetryPolicyM $ \s ->
            fmap (fmap (const 0)) (Retry.getRetryPolicyM policy s)
        }
  traverse (Retry.getRetryPolicyM policy . status) [0 .. 3]
    >>= (@?= [Just 1000000, Just 2000000, Just 4000000, Nothing])
  for_ [(502, 4), (503, 4), (504, 4), (400, 1), (401, 1), (403, 1)] \(code, expectedAttempts) -> do
    attempts <- IORef.newIORef (0 :: Int)
    let app _ respond = do
          IORef.modifyIORef' attempts (+ 1)
          respond (Wai.responseLBS (HTTPTypes.mkStatus code "test") [] "{}")
    Warp.testWithApplication (pure app) \port -> do
      result <- Exception.try @Req.HttpException $ Req.runReq fastConfig $
        Req.req Req.POST (Req.http "127.0.0.1") (Req.ReqBodyJson (Aeson.object [])) Req.bsResponse (Req.port port)
      case result of
        Left _ -> pure ()
        Right _ -> assertFailure "expected HTTP failure after retry budget"
    IORef.readIORef attempts >>= (@?= expectedAttempts)
  attempts <- IORef.newIORef (0 :: Int)
  let recoveringApp _ respond = do
        n <- IORef.atomicModifyIORef' attempts (\n -> (n + 1, n + 1))
        respond (Wai.responseLBS (if n < 3 then HTTPTypes.status502 else HTTPTypes.status200) [] "{}")
  Warp.testWithApplication (pure recoveringApp) \port -> do
    response <- Req.runReq fastConfig $
      Req.req Req.POST (Req.http "127.0.0.1") (Req.ReqBodyJson (Aeson.object [])) Req.bsResponse (Req.port port)
    Req.responseStatusCode response @?= 200
  IORef.readIORef attempts >>= (@?= 3)

testTelegramRichMessageFallback :: IO ()
testTelegramRichMessageFallback = do
  let formatError = Telegram.TelegramAPIError 400 "Bad Request: can't parse rich message" Nothing
      unrelated =
        [ Telegram.TelegramAPIError 400 message Nothing
        | message <-
            [ "Bad Request: chat not found"
            , "Bad Request: message to be replied not found"
            , "Bad Request: message is not modified"
            , "Bad Request: unknown error"
            , "Bad Request: can't parse rich message unrelated"
            ]
        ] <>
        [ Telegram.TelegramTransportError "connection reset"
        , Telegram.TelegramResponseError "invalid JSON"
        , Telegram.TelegramAPIError 429 "Too Many Requests" Nothing
        , Telegram.TelegramAPIError 403 "Forbidden" Nothing
        , Telegram.TelegramAPIError 500 "Bad Request: can't parse rich message" Nothing
        ]
  for_ [formatError, Telegram.TelegramAPIError 400 "Bad Request: can't parse entities: invalid tag" Nothing] \err -> do
    result <- runEff $ TelegramProtocol.withRichMessageFallback "body" (throwIO err) (pure True)
    assertBool "known formatting rejection falls back" result
  for_ ((Text.replicate 4097 "x", formatError) : map ("body",) unrelated) \(body, err) -> do
    result <- runEff $ try @Telegram.TelegramException $
      TelegramProtocol.withRichMessageFallback body (throwIO err) (pure ())
    result @?= Left err
  result <- runEff $ try @Exception.AsyncException $
    TelegramProtocol.withRichMessageFallback "body" (throwIO Exception.ThreadKilled) (pure ())
  result @?= Left Exception.ThreadKilled

testTelegramRateLimitRetries :: IO ()
testTelegramRateLimitRetries = do
  let limited seconds = Telegram.TelegramAPIError 429 "Too Many Requests" $
        Just (Telegram.TelegramResponseParameters seconds Nothing)
  for_ [(limited (Just 2), 3, [2, 2]), (limited Nothing, 1, []),
        (limited (Just (-1)), 1, []), (limited (Just 31), 3, [31, 31]),
        (limited (Just (10 ^ (30 :: Int))), 3, replicate 2 (10 ^ (30 :: Int))),
        (Telegram.TelegramTransportError "timeout", 1, []),
        (Telegram.TelegramAPIError 503 "Unavailable" Nothing, 1, [])] \(err, expectedAttempts, expectedDelays) -> do
    attempts <- IORef.newIORef (0 :: Int)
    delays <- IORef.newIORef []
    result <- runEff $ try @Telegram.TelegramException $
      TelegramProtocol.withTelegramRateLimitRetry
        (\n -> liftIO (IORef.modifyIORef' delays (<> [n])))
        (liftIO (IORef.modifyIORef' attempts (+ 1)) >> throwIO err :: Eff '[IOE] ())
    result @?= Left err
    IORef.readIORef attempts >>= (@?= expectedAttempts)
    IORef.readIORef delays >>= (@?= expectedDelays)
  attempts <- IORef.newIORef (0 :: Int)
  result <- runEff $ TelegramProtocol.withTelegramRateLimitRetry (const (pure ())) do
    n <- liftIO $ IORef.atomicModifyIORef' attempts (\n -> (n + 1, n))
    if n == 0 then throwIO (limited (Just 0)) else pure "sent"
  result @?= ("sent" :: Text)
  IORef.readIORef attempts >>= (@?= 2)
  cancelled <- runEff $ try @Exception.AsyncException $
    TelegramProtocol.withTelegramRateLimitRetry
      (const (throwIO Exception.ThreadKilled))
      (throwIO (limited (Just 1)) :: Eff '[IOE] ())
  cancelled @?= Left Exception.ThreadKilled

testTelegramPollingPermanentFailure :: IO ()
testTelegramPollingPermanentFailure = do
  let failure = Telegram.TelegramAPIError 401 "Unauthorized" Nothing
  result <- Timeout.timeout 1_000_000 $ runEff $ runConcurrent $ startKatipE "telegram-test" "test" $
    interpret @HTTP.HTTP (\_ _ -> throwIO failure) (try @Telegram.TelegramException (TelegramProtocol.getUpdatesRetrying pollingDriver 0))
  case result of
    Just (Left err) -> err @?= failure
    _ -> assertFailure "polling did not propagate the permanent failure"

testTelegramPollingRetryMasking :: IO ()
testTelegramPollingRetryMasking = do
  attempts <- IORef.newIORef []
  let limited = Telegram.TelegramAPIError 429 "Too many requests" $
        Just (Telegram.TelegramResponseParameters (Just 0) Nothing)
  result <- Timeout.timeout 2_000_000 $ runEff $ runConcurrent $ startKatipE "telegram-test" "test" $
    interpret @HTTP.HTTP (\_ -> \case
      HTTP.RunReqWithConfig _ _ -> do
        maskingState <- liftIO Exception.getMaskingState
        count <- liftIO $ IORef.atomicModifyIORef' attempts (\states -> (maskingState : states, length states + 1))
        if count <= 3 then throwIO limited else throwIO ThreadKilled
      _ -> throwIO (Exception.ErrorCall "unexpected HTTP operation")) $
        try @Exception.AsyncException (TelegramProtocol.getUpdatesRetrying pollingDriver 0)
  case result of
    Just (Left Exception.ThreadKilled) -> pure ()
    _ -> assertFailure "expected cancellation on the fourth HTTP attempt"
  IORef.readIORef attempts >>= (@?= replicate 4 Exception.Unmasked)

pollingDriver :: TelegramProtocol.TelegramDriver
pollingDriver = TelegramProtocol.newTelegramDriver (Telegram.Config "test" [] [] [] [] [])

testTelegramTransportNoRetries :: IO ()
testTelegramTransportNoRetries = do
  let config = TelegramProtocol.telegramHttpConfig
  let retry = Req.httpConfigRetryJudgeException config Retry.defaultRetryStatus $
        toException (Client.HttpExceptionRequest Client.defaultRequest Client.ResponseTimeout)
  assertBool "ambiguous delivery must not retry" (not retry)
  for_ [400, 429, 502, 503, 504] \code -> do
    attempts <- IORef.newIORef (0 :: Int)
    let app _ respond = do
          IORef.modifyIORef' attempts (+ 1)
          respond (Wai.responseLBS (HTTPTypes.mkStatus code "test") [] "{}")
    Warp.testWithApplication (pure app) \port -> do
      result <- Exception.try @Req.HttpException $ Req.runReq config $
        Req.req Req.POST (Req.http "127.0.0.1") (Req.ReqBodyJson (Aeson.object [])) Req.bsResponse (Req.port port)
      assertBool "HTTP failure propagates" (isLeft result)
    IORef.readIORef attempts >>= (@?= 1)

testTelegramCommonMarkRendersRichHtml :: IO ()
testTelegramCommonMarkRendersRichHtml = do
  let html = Telegram.formatTelegramRichHtml $ Text.unlines
        [ "# Heading"
        , ""
        , "**bold** ~~old~~ H~2~O x^2^ and $x+y$"
        , ""
        , "- [x] done"
        , "- [ ] todo"
        , ""
        , "| left | right |"
        , "|:-----|------:|"
        , "| 1 | 2 |"
        , ""
        , "[^a]: **detail**"
        , ""
        , "note[^a]"
        , ""
        , "![👍](tg://emoji?id=5368324170671202286) ![tomorrow](tg://time?unix=1647531900&format=wDT)"
        , ""
        , "Inline: \\(E = mc^2\\)"
        , ""
        , "\\[ \\sum_{i=1}^{n} i = \\frac{n(n+1)}{2} \\]"
        , ""
        , "\\[ \\int_{-\\infty}^{\\infty} e^{-x^2}\\,dx = \\sqrt{\\pi} \\]"
        , ""
        , "\\[ A = \\begin{pmatrix} 1 & 2 \\\\ 3 & 4 \\end{pmatrix} \\]"
        , ""
        , "`\\(not math\\)`"
        ]
  traverse_ (\tag -> assertBool ("expected Telegram rich HTML tag: " <> Text.unpack tag <> " in " <> Text.unpack html) (tag `Text.isInfixOf` html))
    [ "<h1>Heading</h1>"
    , "<strong>bold</strong>"
    , "<del>old</del>"
    , "<sub>2</sub>"
    , "<sup>2</sup>"
    , "<tg-math>x+y</tg-math>"
    , "<input type=\"checkbox\" checked=\"\" />"
    , "<table>"
    , "<th align=\"left\">left</th>"
    , "<td align=\"right\">2</td>"
    , "<tg-reference name=\"note-a\">"
    , "<a href=\"#note-a\">[1]</a>"
    , "<tg-emoji emoji-id=\"5368324170671202286\">👍</tg-emoji>"
    , "<tg-time unix=\"1647531900\" format=\"wDT\">tomorrow</tg-time>"
    , "<tg-math>E = mc^2</tg-math>"
    , "<tg-math-block> \\sum_{i=1}^{n} i = \\frac{n(n+1)}{2} </tg-math-block>"
    , "<tg-math-block> \\int_{-\\infty}^{\\infty} e^{-x^2}\\,dx = \\sqrt{\\pi} </tg-math-block>"
    , "<tg-math-block> A = \\begin{pmatrix} 1 &amp; 2 \\\\ 3 &amp; 4 \\end{pmatrix} </tg-math-block>"
    , "<code>\\(not math\\)</code>"
    ]

testTelegramDisplayMathSpansParagraphs :: IO ()
testTelegramDisplayMathSpansParagraphs =
  Telegram.formatTelegramRichHtml input @?= expected
  where
    input = Text.unlines
      [ "\\[ \\begin{pmatrix}X \\\\ Y \\\\ Z\\end{pmatrix}"
      , ""
      , "\\begin{pmatrix} -\\frac{95}{2} & -\\frac{95}{2} & \\frac{277}{12} \\\\ -\\frac{91}{2} & \\frac{91}{2} & 0 \\\\ -6 & -6 & 1 \\end{pmatrix} \\begin{pmatrix}a \\\\ b \\\\ c\\end{pmatrix}. \\tag{2} \\]"
      ]
    expected = "<tg-math-block> \\begin{pmatrix}X \\\\ Y \\\\ Z\\end{pmatrix}\n\n\\begin{pmatrix} -\\frac{95}{2} &amp; -\\frac{95}{2} &amp; \\frac{277}{12} \\\\ -\\frac{91}{2} &amp; \\frac{91}{2} &amp; 0 \\\\ -6 &amp; -6 &amp; 1 \\end{pmatrix} \\begin{pmatrix}a \\\\ b \\\\ c\\end{pmatrix}. \\tag{2} </tg-math-block>"

testTelegramCommonMarkRendersRichMedia :: IO ()
testTelegramCommonMarkRendersRichMedia = do
  let html = Telegram.formatTelegramRichHtml $ Text.unlines
        [ "![](https://example.test/photo.jpg)"
        , ""
        , "![](https://example.test/video.mp4 \"Video caption\")"
        , ""
        , "![](https://example.test/audio.mp3)"
        , ""
        , "$$E = mc^2$$"
        ]
  traverse_ (\tag -> assertBool ("expected Telegram rich media tag: " <> Text.unpack tag <> " in " <> Text.unpack html) (tag `Text.isInfixOf` html))
    [ "<img src=\"https://example.test/photo.jpg\" />"
    , "<figure>"
    , "<video src=\"https://example.test/video.mp4\"></video>"
    , "<figcaption>Video caption</figcaption>"
    , "<audio src=\"https://example.test/audio.mp3\"></audio>"
    , "<tg-math-block>E = mc^2</tg-math-block>"
    ]

testTelegramOkFalseBecomesTelegramExceptionDescription :: IO ()
testTelegramOkFalseBecomesTelegramExceptionDescription = do
  let raw = ByteStringChar8.pack "{\"ok\":false,\"error_code\":400,\"description\":\"Bad Request: can't parse entities\"}"
      parsed = either (error . toText) id (Aeson.eitherDecodeStrict raw :: Either String Telegram.TelegramResult)
  result <- runEff (trySync (Telegram.parseTelegramResult parsed)) :: IO (Either SomeException Telegram.Message)
  case result of
    Left err ->
      exceptionFirstLine err @?= "Bad Request: can't parse entities"
    Right _ ->
      assertFailure "expected TelegramException"

testTelegramErrorMetadata :: IO ()
testTelegramErrorMetadata = do
  let cfg = TelegramTypes.Config "test-secret-token" [] [] [] [] []
      raw = "{\"ok\":false,\"error_code\":429,\"description\":\"test-secret-token limited\",\"parameters\":{\"retry_after\":2,\"migrate_to_chat_id\":-100123}}"
      expected = Telegram.TelegramAPIError 429 "<telegram-token> limited" $
        Just (Telegram.TelegramResponseParameters (Just 2) (Just (-100123)))
  result <- runEff $ try @Telegram.TelegramException $
    TelegramProtocol.decodeTelegramResult cfg raw >>= Telegram.parseTelegramResult @'[IOE] @Aeson.Value
  result @?= Left expected
  -- Real non-2xx responses take the HttpException path, not the JSON-success path.
  let app _ respond = respond (Wai.responseLBS HTTPTypes.status429 [] (LazyByteString.fromStrict raw))
  Warp.testWithApplication (pure app) \port -> do
    response <- Exception.try @Req.HttpException $ Req.runReq TelegramProtocol.telegramHttpConfig $
      Req.req Req.POST (Req.http "127.0.0.1") (Req.ReqBodyJson (Aeson.object [])) Req.bsResponse (Req.port port)
    case response of
      Left err -> TelegramProtocol.telegramHttpException cfg err @?= expected
      Right _ -> assertFailure "expected HTTP 429"
  for_ ["not JSON test-secret-token", "{\"ok\":true,\"result\":null}"] \body -> do
    invalid <- runEff $ try @Telegram.TelegramException $ do
      response <- TelegramProtocol.decodeTelegramResult cfg body
      Telegram.parseTelegramResult response :: Eff '[IOE] Telegram.Message
    case invalid of
      Left (Telegram.TelegramResponseError message) ->
        assertBool "decode errors do not expose response data" (not ("test-secret-token" `Text.isInfixOf` message))
      _ -> assertFailure "expected response decoding failure"
  let transportError = TelegramProtocol.telegramHttpException cfg $
        Req.VanillaHttpException (Client.HttpExceptionRequest
          Client.defaultRequest{Client.path = "/bottest-secret-token/sendMessage"} Client.ResponseTimeout)
  assertBool "transport errors redact the token" $
    not ("test-secret-token" `Text.isInfixOf` Text.pack (show transportError))

exceptionFirstLine :: Exception err => err -> Text
exceptionFirstLine =
  Text.takeWhile (/= '\n') . toText . displayException

testMatrixMessageConvertsToIncomingMessage :: IO ()
testMatrixMessageConvertsToIncomingMessage = do
  let incoming = Matrix.eventToIncomingMessage matrixRoomEvent
  ((.platform) <$> incoming) @?= Just PlatformMatrix
  ((.kind) <$> incoming) @?= Just ChatGroup
  ((.chatAliases) <$> incoming) @?= Just ["!room:example.org"]
  ((.senderUsername) <$> incoming) @?= Just (Just "@alice:example.org")
  ((.text) <$> incoming) @?= Just "hello"

testMatrixStickerRecordsDescription :: IO ()
testMatrixStickerRecordsDescription = do
  let url = "mxc://example.org/sticker" :: Text
      check eventType media expected = do
        let raw = Aeson.object
              [ "type" Aeson..= (eventType :: Text)
              , "sender" Aeson..= ("@alice:example.org" :: Text)
              , "content" Aeson..= Aeson.object (["body" Aeson..= ("👍" :: Text)] <> media)
              ]
        case Aeson.fromJSON raw of
          Aeson.Error err -> assertFailure err
          Aeson.Success event -> do
            let incoming = Matrix.eventToIncomingMessage matrixRoomEvent{Matrix.event = event}
            ((.imageUrls) <$> incoming) @?= Just expected
            ((.imageUrls) <$> Matrix.matrixReferencedMessage event) @?= Just expected
            when (eventType == "m.sticker") $
              ((.text) <$> incoming) @?= Just "[sticker: 👍]"
  check "m.sticker" ["url" Aeson..= url] [url]
  check "m.sticker" [] []
  check "m.room.message" ["url" Aeson..= url] []

testMatrixSyncFindsRoomInvitations :: IO ()
testMatrixSyncFindsRoomInvitations = do
  let response = Aeson.object
        [ "next_batch" Aeson..= ("token" :: Text)
        , "rooms" Aeson..= Aeson.object
            [ "invite" Aeson..= Aeson.object ["!dm:example.org" Aeson..= Aeson.object []]
            ]
        ]
  case Aeson.fromJSON response of
    Aeson.Success syncResponse -> Matrix.syncInvitedRoomIds syncResponse @?= ["!dm:example.org"]
    Aeson.Error err -> assertFailure err

testMatrixRedactionConvertsToDeletedMessage :: IO ()
testMatrixRedactionConvertsToDeletedMessage = do
  let original = matrixRoomEvent.event
      redaction = matrixRoomEvent
        { Matrix.event = original
            { Matrix.type_ = "m.room.redaction"
            , Matrix.raw = Aeson.object
                [ "type" Aeson..= ("m.room.redaction" :: Text)
                , "redacts" Aeson..= ("$deleted:example.org" :: Text)
                ]
            }
        }
      incoming = fromMaybe (error "expected Matrix redaction") (Matrix.eventToIncomingMessage redaction)
  incoming.eventKind @?= IncomingMessageDeleted
  incoming.messageId @?= Just (textMessageId "$deleted:example.org")
  incoming.chatAliases @?= ["!room:example.org"]

testMatrixDirectRoomConvertsToPrivateMessage :: IO ()
testMatrixDirectRoomConvertsToPrivateMessage = do
  let incoming = Matrix.eventToIncomingMessage matrixDirectRoomEvent
  ((.platform) <$> incoming) @?= Just PlatformMatrix
  ((.kind) <$> incoming) @?= Just ChatPrivate
  ((.chatAliases) <$> incoming) @?= Just ["!room:example.org"]
  ((.senderUsername) <$> incoming) @?= Just (Just "@alice:example.org")
  ((.text) <$> incoming) @?= Just "hello"

testMatrixImageMessageIncludesMediaUrl :: IO ()
testMatrixImageMessageIncludesMediaUrl = do
  let incoming = Matrix.eventToIncomingMessage matrixImageRoomEvent
  ((.text) <$> incoming) @?= Just "image.png"
  ((.imageUrls) <$> incoming) @?= Just ["mxc://example.org/plain-image"]

testMatrixEncryptedImageMessageIncludesMediaUrl :: IO ()
testMatrixEncryptedImageMessageIncludesMediaUrl = do
  let incoming = Matrix.eventToIncomingMessage matrixEncryptedImageRoomEvent
  ((.text) <$> incoming) @?= Just "image.png"
  ((.imageUrls) <$> incoming) @?= Just ["mxc://example.org/encrypted-image"]

testMatrixReferencedImageWithoutBodyIncludesMediaUrl :: IO ()
testMatrixReferencedImageWithoutBodyIncludesMediaUrl = do
  let referenced = Matrix.matrixReferencedMessage matrixImageWithoutBodyRoomEvent.event
  ((.text) <$> referenced) @?= Just ""
  ((.imageUrls) <$> referenced) @?= Just ["mxc://example.org/bodyless-image"]

testMatrixReferencedMessageUsesLatestReplacement :: IO ()
testMatrixReferencedMessageUsesLatestReplacement = do
  let latestContent = Aeson.object
        [ "msgtype" Aeson..= ("m.text" :: Text)
        , "body" Aeson..= ("complete" :: Text)
        ]
      latestReplacement = Aeson.object
        [ "content" Aeson..= Aeson.object
            [ "m.new_content" Aeson..= latestContent
            ]
        ]
      event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content{Matrix.body = Just "partial"}
        , Matrix.raw = Aeson.object
            [ "content" Aeson..= Aeson.object
                [ "msgtype" Aeson..= ("m.text" :: Text)
                , "body" Aeson..= ("partial" :: Text)
                ]
            , "unsigned" Aeson..= Aeson.object
                [ "m.relations" Aeson..= Aeson.object
                    [ "m.replace" Aeson..= latestReplacement
                    ]
                ]
            ]
        }
      referenced = Matrix.matrixReferencedMessage event
  ((.messageId) <$> referenced) @?= Just (Just (textMessageId "$event:example.org"))
  ((.text) <$> referenced) @?= Just "complete"

testMatrixFileMessageIncludesMessageFile :: IO ()
testMatrixFileMessageIncludesMessageFile = do
  let roomEvent = matrixRoomEvent
        { Matrix.event = matrixRoomEvent.event
            { Matrix.content = matrixRoomEvent.event.content
                { Matrix.msgtype = Just "m.file"
                , Matrix.body = Just "notes.txt"
                }
            , Matrix.raw = matrixImageRawContent
                [ "msgtype" Aeson..= ("m.file" :: Text)
                , "body" Aeson..= ("notes.txt" :: Text)
                , "url" Aeson..= ("mxc://example.org/notes" :: Text)
                , "info" Aeson..= Aeson.object ["mimetype" Aeson..= ("text/plain" :: Text)]
                ]
            }
        }
      incoming = Matrix.eventToIncomingMessage roomEvent
  ((.files) <$> incoming) @?= Just [MessageFile{name = "notes.txt", ref = "mxc://example.org/notes"}]

testMatrixAudioMessageIncludesMessageFile :: IO ()
testMatrixAudioMessageIncludesMessageFile = do
  let event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content{Matrix.msgtype = Just "m.audio", Matrix.body = Just "voice.ogg"}
        , Matrix.raw = matrixImageRawContent
            [ "msgtype" Aeson..= ("m.audio" :: Text)
            , "body" Aeson..= ("voice.ogg" :: Text)
            , "url" Aeson..= ("mxc://example.org/voice" :: Text)
            , "info" Aeson..= Aeson.object ["mimetype" Aeson..= ("audio/ogg" :: Text)]
            ]
        }
      incoming = Matrix.eventToIncomingMessage matrixRoomEvent{Matrix.event = event}
  ((.files) <$> incoming) @?= Just [MessageFile{name = "voice.ogg", ref = "mxc://example.org/voice"}]

testMatrixVideoMessageIncludesMessageFile :: IO ()
testMatrixVideoMessageIncludesMessageFile = do
  let event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content{Matrix.msgtype = Just "m.video", Matrix.body = Just "clip.mp4"}
        , Matrix.raw = matrixImageRawContent
            [ "msgtype" Aeson..= ("m.video" :: Text)
            , "body" Aeson..= ("clip.mp4" :: Text)
            , "url" Aeson..= ("mxc://example.org/clip" :: Text)
            , "info" Aeson..= Aeson.object ["mimetype" Aeson..= ("video/mp4" :: Text)]
            ]
        }
      incoming = Matrix.eventToIncomingMessage matrixRoomEvent{Matrix.event = event}
  ((.files) <$> incoming) @?= Just [MessageFile{name = "clip.mp4", ref = "mxc://example.org/clip"}]

testMatrixEncryptedImageBytesDecryptAndVerifyCiphertextHash :: IO ()
testMatrixEncryptedImageBytesDecryptAndVerifyCiphertextHash = do
  let key = StrictByteString.replicate 32 0
      iv = StrictByteString.replicate 16 0
      plainText = "Matrix encrypted image bytes"
      cipherText = matrixAes256Ctr key iv plainText
      encryptedKey = TextEncoding.decodeUtf8 (Base64URL.encodeUnpadded key)
      encryptedIv = TextEncoding.decodeUtf8 (Base64.encode iv)
      encryptedSha256 = TextEncoding.decodeUtf8 (Base64.encode (matrixSha256 cipherText))
  chunks <- Matrix.decryptMatrixEncryptedBytesForTest encryptedKey encryptedIv encryptedSha256 [StrictByteString.take 7 cipherText, StrictByteString.drop 7 cipherText]
  StrictByteString.concat chunks @?= plainText

testMatrixMarkdownRendersCustomHtml :: IO ()
testMatrixMarkdownRendersCustomHtml =
  Matrix.formatMatrixMarkdown markdown @?= Just expected
  where
    markdown =
      Text.unlines
        [ "**hi** and `code`"
        , ""
        , "**sum** \\[\\sum_{k=1}^n\n k\\] and \\(1/\\pi\\) and `\\(literal\\)`"
        , ""
        , "$E=mc^2$ and $$a<b$$ and `$x$`"
        , ""
        , "~~old~~"
        , ""
        , "- [x] done"
        , ""
        , "| a | b |"
        , "| - | - |"
        , "| 1 | 2 |"
        ]
    expected =
      Text.intercalate "\n"
        [ "<p><strong>hi</strong> and <code>code</code></p>"
        , "<p><strong>sum</strong> <span data-mx-maths=\"\\sum_{k=1}^n\nk\"><code>\\sum_{k=1}^n\nk</code></span> and <span data-mx-maths=\"1/\\pi\"><code>1/\\pi</code></span> and <code>\\(literal\\)</code></p>"
        , "<p><span data-mx-maths=\"E=mc^2\"><code>E=mc^2</code></span> and <span data-mx-maths=\"a&lt;b\"><code>a&lt;b</code></span> and <code>$x$</code></p>"
        , "<p><del>old</del></p>"
        , "<ul class=\"task-list\">"
        , "<li><input type=\"checkbox\" disabled=\"\" checked=\"\" />done"
        , "</li>"
        , "</ul>"
        , "<table>"
        , "<thead>"
        , "<tr>"
        , "<th>a</th>"
        , "<th>b</th>"
        , "</tr>"
        , "</thead>"
        , "<tbody>"
        , "<tr>"
        , "<td>1</td>"
        , "<td>2</td>"
        , "</tr>"
        , "</tbody>"
        , "</table>"
        ]

testMatrixMarkdownRendersUserIdsAsMentionLinks :: IO ()
testMatrixMarkdownRendersUserIdsAsMentionLinks =
  Matrix.formatMatrixMarkdownWithMentionNames mentionNames "@foo:matrix.org @bar:matrix.org." @?= Just expected
  where
    mentionNames =
      Map.fromList
        [ ("@foo:matrix.org", "Foo")
        , ("@bar:matrix.org", "Bar")
        ]
    expected =
      Text.intercalate "\n"
        [ "<p><a href=\"https://matrix.to/#/@foo:matrix.org\">@Foo</a> <a href=\"https://matrix.to/#/@bar:matrix.org\">@Bar</a>.</p>"
        ]

testMatrixReplyRelationConvertsToReplyMessageId :: IO ()
testMatrixReplyRelationConvertsToReplyMessageId = do
  let incoming = Matrix.eventToIncomingMessage matrixReplyRoomEvent
  ((.replyToMessageId) <$> incoming) @?= Just (Just (textMessageId "$parent:example.org"))

testMatrixReplyRelationStripsMultilineFallback :: IO ()
testMatrixReplyRelationStripsMultilineFallback = do
  let event = matrixReplyRoomEvent
        { Matrix.event = matrixReplyRoomEvent.event
            { Matrix.content = matrixReplyRoomEvent.event.content
                { Matrix.body = Just "> <@alice:example.org> first line\n> \n> second line\n\nreply"
                }
            }
        }
  ((.text) <$> Matrix.eventToIncomingMessage event) @?= Just "reply"

testMatrixReplyRelationStripsEmoteFallback :: IO ()
testMatrixReplyRelationStripsEmoteFallback = do
  let event = matrixReplyRoomEvent
        { Matrix.event = matrixReplyRoomEvent.event
            { Matrix.content = matrixReplyRoomEvent.event.content
                { Matrix.body = Just "> * <@alice:example.org> waves\n\nreply"
                }
            }
        }
  ((.text) <$> Matrix.eventToIncomingMessage event) @?= Just "reply"

testMatrixReplyRelationPreservesOrdinaryLeadingQuote :: IO ()
testMatrixReplyRelationPreservesOrdinaryLeadingQuote = do
  let event = matrixReplyRoomEvent
        { Matrix.event = matrixReplyRoomEvent.event
            { Matrix.content = matrixReplyRoomEvent.event.content
                { Matrix.body = Just "> an ordinary quote\n\nreply"
                }
            }
        }
  ((.text) <$> Matrix.eventToIncomingMessage event) @?= Just "> an ordinary quote\n\nreply"

testMatrixQuoteWithoutReplyRelationIsPreserved :: IO ()
testMatrixQuoteWithoutReplyRelationIsPreserved = do
  let event = matrixRoomEvent
        { Matrix.event = matrixRoomEvent.event
            { Matrix.content = matrixRoomEvent.event.content
                { Matrix.body = Just "> <@alice:example.org> quoted\n\nreply"
                }
            }
        }
  ((.text) <$> Matrix.eventToIncomingMessage event) @?= Just "> <@alice:example.org> quoted\n\nreply"

testMatrixEditEventConvertsToIncomingMessage :: IO ()
testMatrixEditEventConvertsToIncomingMessage = do
  let incoming = Matrix.eventToIncomingMessage matrixEditRoomEvent
  ((.messageId) <$> incoming) @?= Just (Just (textMessageId "$event:example.org"))
  ((.text) <$> incoming) @?= Just "hello"

testMatrixIncompleteStreamEventIsIgnored :: IO ()
testMatrixIncompleteStreamEventIsIgnored =
  assertBool
    "Matrix stream events should not trigger handlers before completion"
    (isNothing (Matrix.eventToIncomingMessage matrixIncompleteStreamRoomEvent))

testMatrixSuperuserIsMarkedInDigest :: IO ()
testMatrixSuperuserIsMarkedInDigest = do
  let incoming = fromMaybe (error "expected incoming Matrix message") $
        Matrix.eventToIncomingMessageWith matrixMentionConfig matrixMentionRoomEvent
  incoming.digest.chatIsAllowed @?= True
  incoming.digest.senderIsAllowed @?= True
  incoming.digest.senderIsSuperuser @?= True
  incoming.digest.mentionsBot @?= True

testMatrixBotMentionUsesMentionsFieldOnly :: IO ()
testMatrixBotMentionUsesMentionsFieldOnly = do
  let incoming = fromMaybe (error "expected incoming Matrix message") $
        Matrix.eventToIncomingMessageWith matrixMentionConfig matrixTextOnlyMentionRoomEvent
  incoming.digest.mentionsBot @?= False

testDiscordMessageConvertsToIncomingMessage :: IO ()
testDiscordMessageConvertsToIncomingMessage = do
  let incoming = Discord.eventToIncomingMessage discordMessage
  ((.platform) <$> incoming) @?= Just PlatformDiscord
  ((.kind) <$> incoming) @?= Just ChatGroup
  ((.chatAliases) <$> incoming) @?= Just ["90001", "80001"]
  ((.senderId) <$> incoming) @?= Just (Just "10001")
  ((.senderUsername) <$> incoming) @?= Just (Just "alice")
  ((.messageId) <$> incoming) @?= Just (Just (textMessageId "70001"))
  ((.replyToMessageId) <$> incoming) @?= Just (Just (textMessageId "60001"))
  ((.mentions) <$> incoming) @?= Just ["424242"]
  ((.imageUrls) <$> incoming) @?= Just ["https://cdn.discordapp.com/image.png"]
  ((.text) <$> incoming) @?= Just "hello <@424242>"

testDiscordStickerRecordsName :: IO ()
testDiscordStickerRecordsName = do
  let message = (discordMessageNoReference "70005")
        { Discord.stickerItems = [Discord.StickerItem "80001" "Wave" 1]
        }
      incoming = Discord.eventToIncomingMessage message
  ((.text) <$> incoming) @?= Just "[sticker: Wave]"

testDiscordDeleteConvertsToDeletedMessage :: IO ()
testDiscordDeleteConvertsToDeletedMessage = do
  let deleted = Discord.DeletedMessage
        { Discord.id = "123456789012345678"
        , Discord.channelId = "987654321098765432"
        , Discord.guildId = Just "111111111111111111"
        , Discord.raw = Aeson.Null
        }
      incoming = Discord.deletedEventToIncomingMessageWith discordConfig deleted
  incoming.eventKind @?= IncomingMessageDeleted
  incoming.messageId @?= Just (textMessageId "123456789012345678")
  incoming.kind @?= ChatGroup

testDiscordSelfMessageIsIgnored :: IO ()
testDiscordSelfMessageIsIgnored =
  assertBool
    "Discord messages sent by the bot itself are ignored"
    (isNothing (Discord.eventToIncomingMessageWith discordConfig discordMessage{Discord.author = discordUser "424242" "krkr" True}))

testDiscordSuperuserAndBotMentionAreMarked :: IO ()
testDiscordSuperuserAndBotMentionAreMarked = do
  let incoming = fromMaybe (error "expected incoming Discord message") $
        Discord.eventToIncomingMessageWith discordConfig discordMessage
  incoming.digest.chatIsAllowed @?= True
  incoming.digest.senderIsAllowed @?= True
  incoming.digest.senderIsSuperuser @?= True
  incoming.digest.mentionsBot @?= True

testDiscordCommonMarkExtensionsRenderDiscordMarkdown :: IO ()
testDiscordCommonMarkExtensionsRenderDiscordMarkdown = do
  Discord.formatDiscordMarkdown "**hi** and `code`" @?= "**hi** and `code`"
  Discord.formatDiscordMarkdown "~~old~~ and [site](https://example.test/a)" @?= "~~old~~ and [site](https://example.test/a)"
  Discord.formatDiscordMarkdown "- [ ] todo\n- [x] **done**" @?= "- [ ] todo\n- [x] **done**"
  Discord.formatDiscordMarkdown "#### details" @?= "-# details"
  Discord.formatDiscordMarkdown "Use $x^2$ and $$y$$" @?= "Use `x^2` and ```\ny\n```"
  Discord.formatDiscordMarkdown "| a | b |\n| - | - |\n| 1 | 2 |" @?= "```\na | b\n1 | 2\n```"

testDiscordAvatarValueIncludesAvatarUrl :: IO ()
testDiscordAvatarValueIncludesAvatarUrl = do
  let customAvatar = (discordUser "10001" "alice" False){Discord.avatar = Just "hash"}
  avatarUrl (fromMaybe (error "expected custom avatar") (Discord.discordUserAvatarValue customAvatar))
    @?= Just "https://cdn.discordapp.com/avatars/10001/hash.png?size=512"

  let defaultAvatar = (discordUser "10001" "alice" False){Discord.avatar = Nothing}
  avatarUrl (fromMaybe (error "expected default avatar") (Discord.discordUserAvatarValue defaultAvatar))
    @?= Just "https://cdn.discordapp.com/embed/avatars/0.png"

testDiscordImageContextIncludesEmbedsAndImageLinks :: IO ()
testDiscordImageContextIncludesEmbedsAndImageLinks = do
  let message = (discordMessageNoReference "70002")
        { Discord.content = "look https://example.test/generated.webp?size=512"
        , Discord.attachments =
            [ Discord.Attachment
                { Discord.id = "2"
                , Discord.filename = "photo.png"
                , Discord.url = "https://cdn.discordapp.com/attachment-without-content-type"
                , Discord.contentType = Nothing
                }
            ]
        , Discord.embeds =
            [ Discord.Embed
                { Discord.image = Just (Discord.EmbedImage "https://example.test/embed.png")
                , Discord.thumbnail = Just (Discord.EmbedImage "https://example.test/thumb.jpg")
                }
            ]
        }
      incoming = fromMaybe (error "expected incoming Discord message") (Discord.eventToIncomingMessage message)
  incoming.imageUrls @?=
    [ "https://cdn.discordapp.com/attachment-without-content-type"
    , "https://example.test/embed.png"
    , "https://example.test/thumb.jpg"
    , "https://example.test/generated.webp?size=512"
    ]

testDiscordDocumentAttachmentBecomesMessageFile :: IO ()
testDiscordDocumentAttachmentBecomesMessageFile = do
  let message = (discordMessageNoReference "70003")
        { Discord.content = "document"
        , Discord.attachments =
            [ Discord.Attachment
                { Discord.id = "3"
                , Discord.filename = "notes.txt"
                , Discord.url = "https://cdn.discordapp.com/notes.txt"
                , Discord.contentType = Just "text/plain"
                }
            ]
        }
      incoming = fromMaybe (error "expected incoming Discord message") (Discord.eventToIncomingMessage message)
  incoming.files @?= [MessageFile{name = "notes.txt", ref = "https://cdn.discordapp.com/notes.txt"}]

testDiscordAudioAttachmentBecomesMessageFile :: IO ()
testDiscordAudioAttachmentBecomesMessageFile = do
  let message = (discordMessageNoReference "70004")
        { Discord.attachments =
            [ Discord.Attachment
                { Discord.id = "4"
                , Discord.filename = "voice.ogg"
                , Discord.url = "https://cdn.discordapp.com/voice.ogg"
                , Discord.contentType = Just "audio/ogg"
                }
            ]
        }
      incoming = fromMaybe (error "expected incoming Discord message") (Discord.eventToIncomingMessage message)
  incoming.files @?= [MessageFile{name = "voice.ogg", ref = "https://cdn.discordapp.com/voice.ogg"}]

avatarUrl :: Aeson.Value -> Maybe Text
avatarUrl =
  AesonTypes.parseMaybe $
    Aeson.withObject "avatar value" (Aeson..: "avatar_url")

qqMessageEvent :: Integer -> QQ.Event
qqMessageEvent userId =
  qqMessageEventWithMessage userId (Aeson.String "hello")

qqMessageEventWithMessage :: Integer -> Aeson.Value -> QQ.Event
qqMessageEventWithMessage userId message =
  QQ.Event
    { time = Just 1
    , selfId = Just qqBotUserId
    , postType = "message"
    , messageType = Just "group"
    , subType = Just "normal"
    , messageId = Just 80001
    , userId = Just userId
    , groupId = Just 90001
    , message = Just message
    , rawMessage = Just "hello"
    , sender = Nothing
    , rawEvent = Aeson.Null
    }

qqRequestEvent :: Text -> Maybe Text -> QQ.Event
qqRequestEvent requestType requestSubType =
  (qqMessageEvent 10001)
    { QQ.postType = "request"
    , QQ.subType = requestSubType
    , QQ.rawEvent = Aeson.object
        ( [ "request_type" Aeson..= requestType
          , "flag" Aeson..= ("request-flag" :: Text)
          ]
            <> maybe [] (pure . ("sub_type" Aeson..=)) requestSubType
        )
    }

qqJoinRequestEvent :: Text -> Text -> Text -> [(AesonKey.Key, Aeson.Value)] -> QQ.Event
qqJoinRequestEvent postType requestType requestSubType fields =
  (qqMessageEvent 10002)
    { QQ.postType = postType
    , QQ.subType = Just requestSubType
    , QQ.rawEvent = Aeson.object
        ( [ "post_type" Aeson..= postType
          , "request_type" Aeson..= requestType
          , "sub_type" Aeson..= requestSubType
          ]
            <> fields
        )
    }

qqInvitationAction :: Text -> Maybe Text -> Aeson.Value
qqInvitationAction action requestSubType =
  Aeson.object
    [ "action" Aeson..= action
    , "params" Aeson..= Aeson.object
        ( [ "flag" Aeson..= ("request-flag" :: Text)
          , "approve" Aeson..= True
          ]
            <> maybe [] (pure . ("sub_type" Aeson..=)) requestSubType
        )
    ]

qqBotUserId :: Integer
qqBotUserId =
  424242

textSegment :: Text -> Aeson.Value
textSegment text =
  Aeson.object
    [ "type" Aeson..= ("text" :: Text)
    , "data" Aeson..= Aeson.object
        [ "text" Aeson..= text
        ]
    ]

imageSegment :: Text -> Aeson.Value
imageSegment url =
  Aeson.object
    [ "type" Aeson..= ("image" :: Text)
    , "data" Aeson..= Aeson.object
        [ "url" Aeson..= url
        ]
    ]

telegramUpdate :: Bool -> Telegram.Update
telegramUpdate fromBot =
  telegramUpdateWithMessage (telegramMessage fromBot)

telegramUpdateWithMessage :: Telegram.Message -> Telegram.Update
telegramUpdateWithMessage message =
  Telegram.Update
    { updateId = 1
    , message = Just message
    , editedMessage = Nothing
    , channelPost = Nothing
    , editedChannelPost = Nothing
    }

telegramMessage :: Bool -> Telegram.Message
telegramMessage fromBot =
  Telegram.Message
    { messageId = 80001
    , date = Nothing
    , messageThreadId = Nothing
    , from = Just (telegramUser fromBot)
    , guestBotCallerUser = Nothing
    , senderChat = Nothing
    , chat = telegramChat
    , quote = Nothing
    , replyToMessage = Nothing
    , text = Just "hello"
    , entities = Nothing
    , caption = Nothing
    , captionEntities = Nothing
    , photo = Nothing
    , document = Nothing
    , audio = Nothing
    , voice = Nothing
    , video = Nothing
    , videoNote = Nothing
    , animation = Nothing
    , sticker = Nothing
    }

telegramUser :: Bool -> Telegram.User
telegramUser fromBot =
  Telegram.User
    { id = 10001
    , isBot = fromBot
    , firstName = "Alice"
    , lastName = Nothing
    , username = Just "alice"
    }

telegramChat :: Telegram.Chat
telegramChat =
  Telegram.Chat
    { id = 90001
    , type_ = Telegram.ChatTypeGroup
    , title = Just "group"
    , username = Nothing
    , firstName = Nothing
    , lastName = Nothing
    }

privateTelegramMessage :: Telegram.Message
privateTelegramMessage =
  (telegramMessage False)
    { Telegram.chat = Telegram.Chat
        { id = 10001
        , type_ = Telegram.ChatTypePrivate
        , title = Nothing
        , username = Just "alice"
        , firstName = Just "Alice"
        , lastName = Nothing
        }
    }

matrixRoomEvent :: Matrix.RoomEvent
matrixRoomEvent =
  Matrix.RoomEvent
    { Matrix.roomId = "!room:example.org"
    , Matrix.roomIsDirect = False
    , Matrix.event = Matrix.Event
        { Matrix.type_ = "m.room.message"
        , Matrix.sender = "@alice:example.org"
        , Matrix.originServerTs = Nothing
        , Matrix.eventId = Just "$event:example.org"
        , Matrix.content = Matrix.EventContent
            { Matrix.msgtype = Just "m.text"
            , Matrix.body = Just "hello"
            , Matrix.mentions = []
            , Matrix.replyToEventId = Nothing
            }
        , Matrix.raw = Aeson.Null
        }
    }

matrixDirectRoomEvent :: Matrix.RoomEvent
matrixDirectRoomEvent =
  matrixRoomEvent{Matrix.roomIsDirect = True}

matrixImageRoomEvent :: Matrix.RoomEvent
matrixImageRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content
            { Matrix.msgtype = Just "m.image"
            , Matrix.body = Just "image.png"
            }
        , Matrix.raw = matrixImageRawContent
            [ "msgtype" Aeson..= ("m.image" :: Text)
            , "body" Aeson..= ("image.png" :: Text)
            , "url" Aeson..= ("mxc://example.org/plain-image" :: Text)
            , "info" Aeson..= Aeson.object
                [ "mimetype" Aeson..= ("image/png" :: Text)
                ]
            ]
        }
    }

matrixEncryptedImageRoomEvent :: Matrix.RoomEvent
matrixEncryptedImageRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content
            { Matrix.msgtype = Just "m.image"
            , Matrix.body = Just "image.png"
            }
        , Matrix.raw = matrixImageRawContent
            [ "msgtype" Aeson..= ("m.image" :: Text)
            , "body" Aeson..= ("image.png" :: Text)
            , "file" Aeson..= Aeson.object
                [ "url" Aeson..= ("mxc://example.org/encrypted-image" :: Text)
                , "key" Aeson..= Aeson.object
                    [ "alg" Aeson..= ("A256CTR" :: Text)
                    , "k" Aeson..= ("AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" :: Text)
                    , "kty" Aeson..= ("oct" :: Text)
                    ]
                , "iv" Aeson..= ("AAAAAAAAAAAAAAAAAAAAAA" :: Text)
                , "hashes" Aeson..= Aeson.object
                    [ "sha256" Aeson..= ("AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" :: Text)
                    ]
                ]
            , "info" Aeson..= Aeson.object
                [ "mimetype" Aeson..= ("image/png" :: Text)
                ]
            ]
        }
    }

matrixImageWithoutBodyRoomEvent :: Matrix.RoomEvent
matrixImageWithoutBodyRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content
            { Matrix.msgtype = Just "m.image"
            , Matrix.body = Nothing
            }
        , Matrix.raw = matrixImageRawContent
            [ "msgtype" Aeson..= ("m.image" :: Text)
            , "url" Aeson..= ("mxc://example.org/bodyless-image" :: Text)
            , "info" Aeson..= Aeson.object
                [ "mimetype" Aeson..= ("image/png" :: Text)
                ]
            ]
        }
    }

matrixImageRawContent :: [AesonTypes.Pair] -> Aeson.Value
matrixImageRawContent content =
  Aeson.object ["content" Aeson..= Aeson.object content]

matrixAes256Ctr :: StrictByteString.ByteString -> StrictByteString.ByteString -> StrictByteString.ByteString -> StrictByteString.ByteString
matrixAes256Ctr key iv bytes =
  let cipher = CryptoError.throwCryptoError (CryptoCipher.cipherInit key :: CryptoError.CryptoFailable CryptoAES.AES256)
      initialIv = fromMaybe (error "invalid AES IV in Matrix test") (CryptoCipher.makeIV iv)
  in CryptoCipher.ctrCombine cipher initialIv bytes

matrixSha256 :: StrictByteString.ByteString -> StrictByteString.ByteString
matrixSha256 bytes =
  ByteArray.convert (CryptoHash.hash bytes :: CryptoHash.Digest CryptoHash.SHA256)

matrixReplyRoomEvent :: Matrix.RoomEvent
matrixReplyRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.content = matrixRoomEvent.event.content
            { Matrix.replyToEventId = Just "$parent:example.org"
            }
        }
    }

matrixEditRoomEvent :: Matrix.RoomEvent
matrixEditRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.raw = Aeson.object
            [ "content" Aeson..= Aeson.object
                [ "m.relates_to" Aeson..= Aeson.object
                    [ "rel_type" Aeson..= ("m.replace" :: Text)
                    , "event_id" Aeson..= ("$event:example.org" :: Text)
                    ]
                ]
            ]
        }
    }

matrixIncompleteStreamRoomEvent :: Matrix.RoomEvent
matrixIncompleteStreamRoomEvent =
  matrixRoomEvent
    { Matrix.event = matrixRoomEvent.event
        { Matrix.raw = Aeson.object
            [ "content" Aeson..= Aeson.object
                [ "body" Aeson..= ("streaming" :: Text)
                , "msgtype" Aeson..= ("m.text" :: Text)
                , "com.pfeiwu.ai.stream" Aeson..= Aeson.object
                    [ "complete" Aeson..= False
                    ]
                ]
            ]
        }
    }

matrixMentionRoomEvent :: Matrix.RoomEvent
matrixMentionRoomEvent =
  Matrix.RoomEvent
    { Matrix.roomId = "!room:example.org"
    , Matrix.roomIsDirect = False
    , Matrix.event = Matrix.Event
        { Matrix.content = Matrix.EventContent
            { Matrix.msgtype = Just "m.text"
            , Matrix.body = Just "hello @bot:example.org"
            , Matrix.mentions = ["@bot:example.org"]
            , Matrix.replyToEventId = Nothing
            }
        , Matrix.type_ = "m.room.message"
        , Matrix.sender = "@alice:example.org"
        , Matrix.originServerTs = Nothing
        , Matrix.eventId = Just "$event:example.org"
        , Matrix.raw = Aeson.Null
        }
    }

matrixTextOnlyMentionRoomEvent :: Matrix.RoomEvent
matrixTextOnlyMentionRoomEvent =
  matrixMentionRoomEvent
    { Matrix.event = matrixMentionRoomEvent.event
        { Matrix.content = matrixMentionRoomEvent.event.content
            { Matrix.mentions = []
            }
        }
    }

matrixMentionConfig :: Matrix.Config
matrixMentionConfig =
  Matrix.Config
    { Matrix.homeserver = "https://matrix.example.org"
    , Matrix.loginUser = Nothing
    , Matrix.loginPassword = Nothing
    , Matrix.deviceId = Nothing
    , Matrix.directRooms = []
    , Matrix.userId = Just "@bot:example.org"
    , Matrix.allowedRooms = ["!room:example.org"]
    , Matrix.superusers = ["@alice:example.org"]
    }

discordConfig :: Discord.Config
discordConfig =
  Discord.Config
    { Discord.botToken = ""
    , Discord.botId = Just "424242"
    , Discord.applicationId = Nothing
    , Discord.allowedGuilds = [80001]
    , Discord.allowedChannels = []
    , Discord.allowedUsers = []
    , Discord.superusers = ["10001"]
    , Discord.gatewayHost = "gateway.discord.gg"
    , Discord.gatewayPath = "/?v=10&encoding=json"
    }

discordMessage :: Discord.Message
discordMessage =
  Discord.Message
    { Discord.id = "70001"
    , Discord.channelId = "90001"
    , Discord.guildId = Just "80001"
    , Discord.timestamp = Nothing
    , Discord.author = discordUser "10001" "alice" False
    , Discord.member = Nothing
    , Discord.content = "hello <@424242>"
    , Discord.attachments =
        [ Discord.Attachment
            { Discord.id = "1"
            , Discord.filename = "image.png"
            , Discord.url = "https://cdn.discordapp.com/image.png"
            , Discord.contentType = Just "image/png"
            }
        ]
    , Discord.embeds = []
    , Discord.stickerItems = []
    , Discord.mentions = [discordUser "424242" "krkr" True]
    , Discord.referencedMessage = Just (discordReferencedMessage "60001")
    , Discord.messageReference = Nothing
    , Discord.raw = Aeson.object ["guild_id" Aeson..= ("80001" :: Text)]
    }

discordReferencedMessage :: Text -> Discord.Message
discordReferencedMessage messageId =
  (discordMessageNoReference messageId)
    { Discord.content = "quoted"
    , Discord.attachments = []
    , Discord.embeds = []
    , Discord.stickerItems = []
    , Discord.mentions = []
    }

discordMessageNoReference :: Text -> Discord.Message
discordMessageNoReference messageId =
  Discord.Message
    { Discord.id = messageId
    , Discord.channelId = "90001"
    , Discord.guildId = Just "80001"
    , Discord.timestamp = Nothing
    , Discord.author = discordUser "20001" "bob" False
    , Discord.member = Nothing
    , Discord.content = ""
    , Discord.attachments = []
    , Discord.embeds = []
    , Discord.stickerItems = []
    , Discord.mentions = []
    , Discord.referencedMessage = Nothing
    , Discord.messageReference = Nothing
    , Discord.raw = Aeson.object ["guild_id" Aeson..= ("80001" :: Text)]
    }

discordUser :: Text -> Text -> Bool -> Discord.User
discordUser userId username fromBot =
  Discord.User
    { Discord.id = userId
    , Discord.username = Just username
    , Discord.globalName = Nothing
    , Discord.bot = fromBot
    , Discord.avatar = Nothing
    }


testIncomingTimestamps :: Assertion
testIncomingTimestamps = do
  let expected = posixSecondsToUTCTime 1700000000
      decode :: Aeson.FromJSON a => Aeson.Value -> a
      decode value = case Aeson.fromJSON value of
        Aeson.Success result -> result
        Aeson.Error err -> error (toText err)
      telegram = decode (Aeson.object
        [ "message_id" Aeson..= (1 :: Int), "date" Aeson..= (1700000000 :: Integer)
        , "chat" Aeson..= telegramChat, "from" Aeson..= telegramUser False
        , "text" Aeson..= ("hello" :: Text)
        ])
      discord = decode (Aeson.object
        [ "id" Aeson..= ("1" :: Text), "channel_id" Aeson..= ("2" :: Text)
        , "author" Aeson..= Aeson.object ["id" Aeson..= ("3" :: Text)]
        , "content" Aeson..= ("hello" :: Text)
        , "timestamp" Aeson..= ("2023-11-14T22:13:20Z" :: Text)
        ])
      matrix = decode (Aeson.object
        [ "type" Aeson..= ("m.room.message" :: Text), "sender" Aeson..= ("@alice:example.org" :: Text)
        , "origin_server_ts" Aeson..= (1700000000123 :: Integer)
        , "content" Aeson..= Aeson.object ["msgtype" Aeson..= ("m.text" :: Text), "body" Aeson..= ("hello" :: Text)]
        ])
      messages =
        [ (QQ.eventToIncomingMessage (qqMessageEvent 10001){QQ.time = Just 1700000000}, expected)
        , (Telegram.updateToIncomingMessage (telegramUpdateWithMessage telegram), expected)
        , (Discord.eventToIncomingMessage discord, expected)
        , (Matrix.eventToIncomingMessage matrixRoomEvent{Matrix.event = matrix}, posixSecondsToUTCTime 1700000000.123)
        ]
  for_ messages \(incoming, time) -> case incoming of
    Nothing -> assertFailure "expected normalized incoming message"
    Just message -> do
      message.timestamp @?= Just time
      (decode (Aeson.toJSON message) :: IncomingMessage).timestamp @?= Just time
      let invocation = PluginProtocol.RouteInvokeParams "call" "route" message "" 30
      (decode (Aeson.toJSON invocation) :: PluginProtocol.RouteInvokeParams).message.timestamp @?= Just time
  (Discord.deletedEventToIncomingMessageWith discordConfig (Discord.DeletedMessage "1" "2" Nothing Aeson.Null)).timestamp @?= Nothing

testChatTranscript :: Assertion
testChatTranscript = for_ ["", "system"] $ \system -> do
  let input = inputWithImages "first" ["https://example.invalid/a.png", "https://example.invalid/b.png"]
      transcript = ChatTranscript.appendUserInput (inputWithImages "second" [])
        (ChatTranscript.startWithSystemAndUserInput system input)
      expected = [LLM.systemText system | not (Text.null system)]
        <> [ LLM.userWithImages "first" ["https://example.invalid/a.png", "https://example.invalid/b.png"]
           , LLM.userText "second"
           ]
  Aeson.toJSON (toList transcript.messages) @?= Aeson.toJSON expected


testTelegramGuestBot :: IO ()
testTelegramGuestBot = do
  let caller = Telegram.User 987654 False "Caller" Nothing Nothing
      value = case Aeson.toJSON (telegramMessage True) of
        Aeson.Object o -> Aeson.Object (AesonKeyMap.insert "guest_bot_caller_user" (Aeson.toJSON caller) o)
        _ -> error "expected object"
  message <- case Aeson.fromJSON value of
    Aeson.Error err -> assertFailure err
    Aeson.Success parsed -> pure parsed
  incoming <- maybe (assertFailure "guest bot was dropped") pure
    (Telegram.updateToIncomingMessage (telegramUpdateWithMessage message))
  incoming.senderId @?= Just "10001"
  assertBool "guest bots in private chats remain ignored" $ isNothing $
    Telegram.updateToIncomingMessage (telegramUpdateWithMessage message{Telegram.chat = privateTelegramMessage.chat})
  let parseCaller = Aeson.withObject "message" \o -> do
        user <- o Aeson..: "guest_bot_caller_user"
        user Aeson..: "id"
  AesonTypes.parseEither parseCaller incoming.raw @?= Right (987654 :: Integer)
  let request = TelegramProtocol.BanChatMemberRequest (-100123) 987654 Nothing
  Aeson.toJSON request @?= Aeson.object
    ["chat_id" Aeson..= (-100123 :: Integer), "user_id" Aeson..= (987654 :: Integer)]
  TelegramProtocol.telegramMethod request @?= "banChatMember"


testMemberBanRequests :: IO ()
testMemberBanRequests = do
  let qq = fromMaybe (error "expected QQ message") (QQ.eventToIncomingMessage (qqMessageEvent 10001))
      discord = fromMaybe (error "expected Discord message") (Discord.eventToIncomingMessage discordMessage)
      matrix = fromMaybe (error "expected Matrix message") (Matrix.eventToIncomingMessage matrixRoomEvent)
  QQ.banMemberRequest qq{chatId = Just "12345"} "98765" @?= Just (Aeson.object
    [ "action" Aeson..= ("set_group_kick" :: Text)
    , "params" Aeson..= Aeson.object
        [ "group_id" Aeson..= (12345 :: Int)
        , "user_id" Aeson..= (98765 :: Int)
        , "reject_add_request" Aeson..= True
        ]
    ])
  for_ ["", "0", "-1", "bogus"] \user -> do
    QQ.banMemberRequest qq user @?= Nothing
    Discord.banMemberRequest discord user @?= Nothing
  QQ.banMemberRequest qq{kind = ChatPrivate} "98765" @?= Nothing
  QQ.banMemberRequest qq{chatId = Nothing} "98765" @?= Nothing
  Discord.banMemberRequest discord "98765" @?= Just ("80001", "98765")
  Discord.banMemberRequest discord{raw = Aeson.Null} "98765" @?= Nothing
  Discord.banMemberRequest discord{kind = ChatPrivate} "98765" @?= Nothing
  for_ ["!room:example.org", "!opaqueRoomId"] \room ->
    Matrix.banMemberRequest matrix{chatAliases = [room]} "@other:elsewhere.org"
      @?= Just (MatrixProtocol.MatrixBanMember (MatrixProtocol.matrixRoomId room) "@other:elsewhere.org")
  Matrix.banMemberRequest matrix{chatAliases = []} "@other:elsewhere.org" @?= Nothing
  Matrix.banMemberRequest matrix{chatAliases = ["#alias:example.org"]} "@other:elsewhere.org" @?= Nothing
  for_ ["", "other", "@:example.org", "@other:"] \user ->
    Matrix.banMemberRequest matrix user @?= Nothing

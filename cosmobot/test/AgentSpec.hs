{-# LANGUAGE OverloadedLabels #-}

module Main (main) where

import qualified Bot.Agent.Tools.Common as BotTools
import Bot.Agent.Types (BotTool, BotRuntime)
import Bot.Chat.Transcript (appendAssistant)
import qualified Bot.Agent as Agent
import qualified Bot.Agent.Tool as AgentTool
import qualified Bot.Agent.Tools as AgentTools
import qualified Bot.Agent.Tools.Web as WebTools
import qualified Bot.Agent.Core as AgentCore
import Bot.Agent.Control (finishToolTurn)
import qualified Bot.Agent.Runtime as CoreRuntime
import qualified Bot.Agent.Middleware.ToolTiming as ToolTiming
import Bot.Agent.Middleware.TranscriptSnapshot (withTranscriptSnapshots)
import qualified Bot.Agent.Middleware.Python as PythonMiddleware
import qualified Bot.Agent.Middleware.RecursiveTranscript as RecursiveTranscript
import qualified Bot.Agent.Middleware.Observation as AgentObservation
import qualified Bot.Agent.Middleware.Observation.Types as ObservationTypes
import qualified Bot.Agent.Middleware.ToolResultCompaction as ToolResultCompaction
import qualified Bot.Agent.Middleware.Tools as ToolMiddleware
import qualified Bot.Agent.Program.Python as PythonProgram
import qualified Bot.Agent.Tools.Audio as AudioTools
import qualified Bot.Agent.Tools.Chat as ChatTools
import qualified Bot.Agent.Tools.Continuation as ContinuationTools
import qualified Bot.Agent.Tools.Files as FileTools
import qualified Bot.Agent.Tools.Image as ImageTools
import qualified Bot.Agent.Tools.Media as MediaTools
import qualified Bot.Agent.Tools.Matrix as MatrixTools
import qualified Bot.Agent.Tools.Meta as MetaTools
import qualified Bot.Agent.Tools.Python as PythonTools
import qualified Bot.Agent.Tools.Sandbox as SandboxTools
import qualified Bot.Agent.Tools.Skills as SkillsTools
import qualified Bot.Agent.Tools.SubAgent as SubAgentTools
import qualified Bot.Agent.Tools.Terminal as TerminalTools
import qualified Bot.Agent.Tools.Transcript as TranscriptTools
import qualified Bot.Agent.Tools.Workspace as WorkspaceTools
import qualified Bot.Agent.Types as AgentTypes
import qualified Bot.Agent.ToolRegistry as ToolRegistry
import Bot.Agent.Tools.Shell (runBashSafe, runBashTool)
import qualified Bot.Agent.Tools.Shell as ShellTools
import qualified Bot.AgentAudit.Storage as AgentAuditStorage
import Bot.Agent.Tools.Common (UseLimit (..), chatTag, newUseLimiter, workTag)
import Bot.Chat.Driver.Types (ChatDriverEffects)
import qualified Bot.Chat.Driver.Types as Driver
import qualified Bot.Chat.Driver as ChatDriver
import qualified Bot.Concurrency.Manager as ConcurrencyManager
import Bot.Core.Thread
import Bot.Core.Transcript hiding (appendAssistant)
import qualified Bot.Core.ReplyBody as ReplyBody
import Bot.Core.Route (runHandlers)
import qualified Bot.Effect.AgentAudit as AgentAudit
import qualified Bot.Effect.Agent as AgentEffect
import qualified Bot.Effect.ACP as ACP
import qualified Bot.Effect.Chat as Chat
import qualified Bot.Effect.ChatLog as ChatLog
import qualified Bot.Effect.Concurrency as Concurrency
import qualified Bot.Effect.HTTP as HTTP
import qualified Bot.Effect.LLM as LLM
import qualified Bot.Effect.Media as Media
import qualified Bot.Effect.Plugin as Plugin
import qualified Bot.Effect.Telegram as Telegram
import qualified Bot.Agent.Tools.Telegram as TelegramTools
import qualified Bot.Effect.Matrix as Matrix
import qualified Bot.Media.Config as MediaConfig
import qualified Bot.Media.Interpreter as MediaInterpreter
import qualified Bot.LLM.Config as LLMConfig
import qualified Bot.LLM as LLMInterpreter
import qualified Bot.LLM.OpenAI as LLMTransport
import qualified Bot.LLM.Provider as LLMProvider
import qualified Bot.LLM.Provider as ImageConfig (ImageProviderConfig (..))
import qualified Bot.LLM.Provider as AudioConfig (AudioProviderConfig (..))
import qualified Bot.LLM.Test as LLMTest
import qualified Bot.Effect.Memory as Memory
import qualified Bot.Effect.Resource as ResourceEffect
import qualified Bot.Effect.Scheduler as Scheduler
import qualified Bot.Effect.Skills as Skills
import qualified Bot.Effect.Storage as StorageEffect
import qualified Bot.Effect.Typst as Typst
import qualified Bot.Memory as MemoryStore
import qualified Bot.Resource as ResourceManager
import qualified Bot.Resource.SubAgent as SubAgentResource
import qualified Bot.Scheduler as ApplicationScheduler
import qualified Bot.Skills as SkillsStore
import Bot.Core.Message
import qualified Bot.Core.Message as Message
import qualified Bot.Session as Session
import Bot.Handler.Ask (askHandlers)
import Bot.Handler.Ask.Config (AskHandlerConfig (..))
import Bot.Handler.Audit (auditHandlers)
import Bot.Handler.Console (consoleHandlers)
import Bot.Handler.Console.Config (ConsoleHandlerConfig (..))
import qualified Bot.HTTP as HTTP
import qualified Bot.Log as Log
import qualified Bot.Storage.Session as SessionStorage
import qualified Bot.Resource.Command as Command
import Bot.Storage.Thread
import qualified Bot.Storage.SQLite as StorageSQLite
import qualified Bot.System.Typst.Test as TypstTest
import qualified Bot.System.Typst.Types as TypstTypes
import qualified Bot.Util.HList as HList
import qualified Control.Exception as Exception
import qualified Bot.LLM.Types as LLMTypes
import qualified Bot.Storage.AgentTranscript as AgentTranscript
import qualified Bot.Effect.Clock as Clock
import qualified Bot.System.Clock as Clock
import Bot.Prelude
import qualified Bot.Chat.Driver.Telegram.Protocol as TelegramProtocol
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as AesonKey
import qualified Data.Aeson.KeyMap as AesonKeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as StrictByteString
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Foldable as Foldable
import qualified Data.IORef as IORef
import qualified Data.List as List
import qualified Data.Sequence as Seq
import qualified Streaming.ByteString as Q
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import qualified Data.Text.IO as TextIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, getCurrentTime)
import Data.Unique
import qualified Effectful.Concurrent.MVar as MVar
import qualified Effectful.Resource as EffectfulResource
import Effectful.FileSystem (FileSystem, runFileSystem)
import qualified Effectful.FileSystem as FS
import qualified Effectful.FileSystem.IO.ByteString as FSByteString
import Effectful.Process (Process, runProcess)
import qualified Effectful.Concurrent.Async as Async
import qualified Effectful.Process.Typed as TypedProcess
import Effectful.Timeout (Timeout, runTimeout, timeout)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTPInternal
import qualified Network.HTTP.Req as Req
import qualified Network.HTTP.Types.Status as HTTPStatus
import qualified Network.HTTP.Types.Version as HTTPVersion
import qualified Streaming.Prelude as S
import System.Directory
import System.FilePath
import System.IO.Error (catchIOError)
import System.Posix.Signals (nullSignal, signalProcess)
import qualified System.Process as Process
import Test.Tasty hiding (Timeout)
import Test.Tasty.HUnit

type AgentStack =
  '[ ACP.ACP
   , Telegram.Telegram
   , Matrix.Matrix
   , Chat.Chat
   , AgentAudit.AgentAudit
   , AgentEffect.Agent
   , Plugin.Plugin
   , ChatLog.ChatLog
   , LLM.LLM
   , Media.Media
   , Skills.Skills
   , Memory.Memory
   , Scheduler.Scheduler
   , Typst.Typst
   , HTTP.HTTP
   , ResourceEffect.Resource
   , EffectfulResource.Resource
   , Concurrency.Concurrency
   , StorageEffect.Storage
   , KatipE
   , Clock.Clock
   , Prim
   , Fail
   , Concurrent
   , Timeout
   , Process
   , FileSystem
   , IOE
   ]

data NoopChatDriver =
  NoopChatDriver

instance Driver.ChatDriver NoopChatDriver where
  driverPlatform _ = PlatformTelegram

data AgentMockChatDriver es = AgentMockChatDriver
  { agentReply :: IncomingMessage -> Text -> Eff es (Either Text MessageId)
  , agentReplyAudio :: IncomingMessage -> Text -> Maybe Text -> Eff es (Either Text MessageId)
  , agentUploadFile :: IncomingMessage -> FilePath -> Maybe Text -> Eff es (Either Text MessageId)
  , agentEditMessage :: IncomingMessage -> MessageId -> Text -> Eff es Bool
  , agentMessageOutPolicy :: IncomingMessage -> Eff es Chat.MessageOutPolicy
  , agentFetchMessage :: IncomingMessage -> MessageId -> Eff es (Maybe ReferencedMessage)
  , agentUserAvatar :: IncomingMessage -> Text -> Eff es (Maybe Aeson.Value)
  , agentSetRunTyping :: IncomingMessage -> Text -> Maybe Int -> Eff es ()
  }

instance Driver.ChatDriver (AgentMockChatDriver es0) where
  type ChatDriverEffects (AgentMockChatDriver es0) es = es ~ es0
  driverPlatform _ = PlatformTelegram
  sendReplyMessage driver = driver.agentReply
  replyAudio driver = driver.agentReplyAudio
  uploadFile driver = driver.agentUploadFile
  editMessage driver message messageId body =
    driver.agentEditMessage message messageId body
  messageOutPolicy driver = driver.agentMessageOutPolicy
  getMessageContent driver = driver.agentFetchMessage
  getUserAvatar driver = driver.agentUserAvatar
  setRunTyping driver = driver.agentSetRunTyping

defaultAgentMockChatDriver :: AgentMockChatDriver es
defaultAgentMockChatDriver =
  AgentMockChatDriver
    { agentReply = \_ _ -> pure (Left "noop reply")
    , agentReplyAudio = \_ _ _ -> pure (Right "audio")
    , agentUploadFile = \_ _ _ -> pure (Right "upload")
    , agentEditMessage = \_ _ _ -> pure False
    , agentMessageOutPolicy = \_ -> pure (Chat.ChunkedMessage 1800)
    , agentFetchMessage = \_ _ -> pure Nothing
    , agentUserAvatar = \_ _ -> pure Nothing
    , agentSetRunTyping = \_ _ _ -> pure ()
    }

data ChatMock = ChatMock
  { replies :: !(Maybe (IORef.IORef [Text]))
  , replyId :: !(Maybe MessageId)
  , userAvatar :: !(Maybe Aeson.Value)
  }

data StreamingAnswer = StreamingAnswer
  { chunks :: ![Text]
  , answer :: !LLM.ChatAnswer
  }

data ImageGenerateCall = ImageGenerateCall
  { prompt :: !Text
  , imageRefs :: ![Text]
  , options :: !LLM.ImageRequestOptions
  }
  deriving (Eq, Show)

data ImageEditCall = ImageEditCall
  { prompt :: !Text
  , imageRefs :: ![Text]
  , maskRef :: !(Maybe Text)
  , options :: !LLM.ImageRequestOptions
  }
  deriving (Eq, Show)

data AudioGenerateCall = AudioGenerateCall
  { prompt :: !Text
  , options :: !LLM.AudioRequestOptions
  }
  deriving (Eq, Show)

main :: IO ()
main =
  defaultMain $
    testGroup "agent"
      [ testCase "schedule tool creates a queryable pending schedule" testScheduleToolCreatesQueryableSchedule
      , testCase "scheduled action continues its source thread without a fake command" testScheduledActionContinuesSourceThread
      , testCase "tool argument DSL shares schema, decoding, and reader context" testToolArgumentDSL
      , testCase "dynamic tool visibility is frozen for each model turn" testDynamicToolVisibilitySnapshot
      , testCase "Python nested tools reuse frozen registry dispatch without transcript entries" testPythonNestedRegistryDispatch
      , testCase "Python configuration controls visibility, description, and nested budget" testPythonConfiguration
      , testCase "Python action middleware preserves root and managed-child metadata" testPythonActionMiddlewareMetadata
      , testCase "Python resource protocol resumes the existing continuation" testPythonResourceContinuation
      , testCase "Python rejects every program control before starting a sibling" testPythonRejectsProgramControls
      , testCase "Python nested ids, ordering, and budget are host-owned" testPythonNestedIdsAndBudget
      , testCase "Python outer and nested calls retain distinct audit and message scopes" testPythonControlAndNestedScopes
      , testCase "malformed Python call keeps outer lifecycle without entering interpreter" testPythonMalformedControlLifecycle
      , testCase "mixed Python model batch reaches no control or ordinary call scope" testPythonMixedBatchHasNoCallSideEffects
      , testCase "tool tags are enabled from the thread transcript" testToolTagsEnabledFromTranscript
      , testCase "ACP client file tools are ACP-only" testAcpClientFileToolsAreAcpOnly
      , testCase "terminal and sandbox tools respect their scopes" testTerminalAndSandboxToolScopes
      , testCase "sandbox workspace and subagent creation require explicit names" testResourceToolNames
      , testCase "telegram request permissions, arguments and dispatch" testTelegramRequestTool
      , testCase "matrix request tool is Matrix-superuser-only" testMatrixRequestToolScope
      , testCase "structured subagents join, consume explicit waits, and respect budgets" testStructuredSubagents
      , testCase "structured join wakes for one child and resumes before the other finishes" testStructuredWakeAny
      , testCase "structured parent cancellation joins child cleanup" testStructuredCancellation
      , testCase "subagent waits retain the captured run across another send" testSubagentWaitRunIdentity
      , testCase "subagent lifecycle is shared within a chat" testSubAgentLifecycle
      , testCase "subagent wait operations avoid polling without cancelling work" testSubAgentWaitOperations
      , testCase "send reply tool uses chat effect and records bot message" testSendReplyToolUsesChatEffect
      , testCase "send message tool omits the reply target" testSendMessageToolOmitsReplyTarget
      , testCase "tool reply middleware normalizes reply images" testToolReplyMiddlewareNormalizesReplyImages
      , testCase "tool reply middleware rejects uncached remote images" testToolReplyMiddlewareRejectsUncachedRemoteImages
      , testCase "send file tool uploads via chat effect" testSendFileToolUploadsViaChatEffect
      , testCase "send file tool reports upload failure" testSendFileToolReportsUploadFailure
      , testCase "send file tool is noisy and superuser-only" testSendFileToolIsNoisyAndSuperuserOnly
      , testCase "chat upload filenames are safe basenames" testUploadFileName
      , testCase "send_media uploads cached media for normal users" testSendMediaToolUploadsCachedMedia
      , testCase "successful media sends record every platform" testSuccessfulMediaSendsRecordEveryPlatform
      , testCase "chatlog tool filters by sender" testChatLogToolFiltersBySender
      , testCase "chatlog tool treats a blank sender as no filter" testChatLogToolIgnoresBlankSender
      , testCase "current sender chatlog tool queries global and dm scopes" testCurrentSenderChatLogToolQueriesChatLog
      , testCase "reaction tool preserves native payloads and resolves message ids" testAddReactionTool
      , testCase "user avatar tool queries chat effect" testUserAvatarToolQueriesChatEffect
      , testCase "user avatar tool requires user id" testUserAvatarToolRequiresUserId
      , testCase "user avatar tool rejects zero user id" testUserAvatarToolRejectsZeroUserId
      , testCase "typst_render tool renders and sends an image" testTypstToImageToolRendersAndSendsImage
      , testCase "image_edit tool edits current message image and sends result" testEditImageToolEditsCurrentMessageImageAndSendsResult
      , testCase "ask handler passes referenced images to image_edit tool" testAskHandlerPassesReferencedImagesToEditImageTool
      , testCase "ask handler includes referenced image URLs in text context" testAskHandlerIncludesReferencedImageUrlsInTextContext
      , testCase "ask handler includes current and referenced files in text context" testAskHandlerIncludesFilesInTextContext
      , testCase "ask and draw expose replied-message failures to the LLM" testAskHandlerIncludesReferencedFailure
      , testCase "ask handler requires mention for group non-bot replies but not private replies" testAskHandlerHandlesReplyToNonBotMessageByChatKind
      , testCase "LLM failure replies remain linked to their thread" testLLMFailureReplyLinksThread
      , testCase "image_generate tool passes image request options" testGenerateImageToolPassesImageRequestOptions
      , testCase "image tools reject invalid animation arguments before calling LLM" testImageToolsRejectInvalidAnimation
      , testCase "image_cache tool caches image for current context" testViewImageToolCachesImageForContext
      , testCase "image_view rejects local file URLs without reading them" testViewImageToolRejectsLocalFileUrls
      , testCase "media_text reads cached media text slices" testReadMediaTextToolReadsCachedSlices
      , testCase "media_to_file returns cache path without media context" testMediaToFileReturnsCachePath
      , testCase "audio_generate tool uses configured audio options and sends audio" testGenerateAudioToolUsesConfiguredAudioOptions
      , testCase "image_edit tool passes image request options" testEditImageToolPassesImageRequestOptions
      , testCase "agent request merges current message context into system prompt" testAgentRequestMergesCurrentMessageContextIntoSystemPrompt
      , testCase "agent compacts old transcript context before model turn" testAgentCompactsOldTranscriptContextBeforeModelTurn
      , testCase "recursive transcript externalizes only the model view" testRecursiveTranscriptExternalizesModelView
      , testCase "recursive transcript records every flush" testRecursiveTranscriptRecordsEveryFlush
      , testCase "recursive transcript query can launch nested child agents" testRecursiveTranscriptQueryLaunchesNestedChildren
      , testCase "recursive transcript child reads hidden canonical evidence" testRecursiveTranscriptChildReadsHiddenEvidence
      , testCase "transcript search returns only regex matches" testTranscriptSearchRegex
      , testCase "transcript read caps ranges at 200 messages" testTranscriptReadCapsRange
      , testCase "agent announces context compaction" testAgentAnnouncesContextCompaction
      , testCase "agent resumes nested continuations with JSON values" testAgentResumesNestedContinuations
      , testCase "agent rejects continuation calls mixed with sibling tools" testAgentRejectsConcurrentContinuationCalls
      , testCase "agent does not intercept unexposed continuation tools" testAgentDoesNotInterceptUnexposedContinuationTools
      , testCase "agent may resume a continuation at the tool limit" testAgentResumesContinuationAtToolLimit
      , testCase "steering interrupts subagent and command waits without cancelling work" testSteeringInterruptsWaits
      , testCase "subagent steering wakes its command wait" testSubagentSteeringWait
      , testCase "steering interrupts ACP terminal waits and joins waiter cleanup" testSteeringInterruptsTerminal
      , testCase "steering interrupts structured joins and preserves child results" testSteeringInterruptsJoin
      , testCase "agent steering continues after a final answer" testAgentSteeringContinuesAfterFinalAnswer
      , testCase "agent steering preserves surrounding model middleware" testAgentSteeringPreservesModelMiddleware
      , testCase "agent steering waits for complete tool results" testAgentSteeringWaitsForToolResults
      , testCase "agent steering clears saved continuations" testAgentSteeringClearsContinuations
      , testCase "typing notification runs concurrently with the agent" testTypingNotificationRunsConcurrently
      , testCase "ask handler system context includes configured bot and sender ids" testAskHandlerSystemContextIncludesConfiguredBotAndSenderIds
      , testCase "ask handler system context uses message bot id" testAskHandlerSystemContextUsesMessageBotId
      , testCase "ask handler injects startup skill metadata" testAskHandlerInjectsStartupSkillMetadata
      , testCase "ask handler labels group messages once across turns" testAskHandlerGroupIdentity
      , testCase "ask handler routes replies to active aliases as steering" testAskHandlerRoutesActiveReplyAsSteering
      , testCase "group reply from another sender does not continue a finished user alias" testGroupReplyDoesNotContinueFinishedUserAlias
      , testCase "ask handler continues a finished bot reply" testAskHandlerContinuesFinishedBotReply
      , testCase "thread replies use chat-kind admission with text and bot-image history" testThreadReplyAdmission
      , testCase "load_skill loads only advertised skill instructions" testLoadSkillLoadsAdvertisedSkillInstructions
      , testCase "load_skill adds relative skill files to context" testLoadSkillAddsRelativeFileToContext
      , testCase "ask handler announces noisy tool calls with audit id" testAskHandlerAnnouncesNoisyToolCallsWithAuditId
      , testCase "ask handler flushes streamed content before tool calls" testAskHandlerFlushesStreamedContentBeforeToolCalls
      , testCase "agent streams tool request content before tool notification" testAgentStreamsToolRequestContentBeforeToolNotification
      , testCase "agent audit records tool events" testAgentAuditRecordsToolEvents
      , testCase "agent audit decodes legacy run strategy" testAgentAuditDecodesLegacyRunStrategy
      , testCase "SQLite storage pool runs actions concurrently" testSQLiteStoragePoolRunsActionsConcurrently
      , testCase "SQLite immediate transactions wait for the writer lock" testSQLiteImmediateTransactionsWait
      , testCase "thread stats accumulate the replied branch" testThreadStatsAccumulateRepliedBranch
      , testCase "thread stats and audit include active steerable replies" testThreadStatsShowActiveRunningTools
      , testCase "thread audit is scoped by platform, chat, and run occurrence" testThreadAuditScope
      , testCase "agent audit recent records exclude synthetic restarted runs" testAgentAuditRecentRecordsExcludeSyntheticRestartedRuns
      , testCase "agent audit storage omits large tool results" testAgentAuditStorageOmitsLargeToolResults
      , testCase "agent omits large tool results only after one model turn consumes them" testAgentOmitsLargeToolResultAfterOneModelTurnConsumesIt
      , testCase "agent hard-limits immediate tool results" testAgentHardLimitsImmediateToolResults
      , testCase "agent stream does not install timing policy" testAgentStreamWithoutTiming
      , testCase "tool timing preserves per-call outcomes and cancellation" testToolTiming
      , testCase "tool timing survives compaction boundaries" testToolTimingCompaction
      , testCase "agent audit records structured tool failure category" testAgentAuditRecordsStructuredToolFailureCategory
      , testCase "chat answer JSON remains object compatible" testChatAnswerJsonRemainsObjectCompatible
      , testCase "reply body parses structured content" testReplyBodyParsesStructuredContent
      , testCase "LLM tool request content streams immediately when enabled" testLLMToolRequestContentStreamsImmediatelyWhenEnabled
      , testCase "LLM streaming response preserves token usage" testLLMStreamingResponsePreservesTokenUsage
      , testCase "LLM image stream request asks only for final image" testLLMImageStreamRequestAsksOnlyForFinalImage
      , testCase "GIF requests disable streaming and override provider defaults" testLLMGifRequest
      , testCase "GIF animation controls enforce endpoint and range limits" testLLMGifOptions
      , testCase "GIF generation requests JSON and stores GIF metadata" testLLMGifTransport
      , testCase "LLM audio speech request includes provider options" testLLMAudioSpeechRequestIncludesProviderOptions
      , testCase "LLM image stream completed event yields final image bytes" testLLMImageStreamCompletedEventYieldsFinalImage
      , testCase "LLM image edit stream completed event yields final image bytes" testLLMImageEditStreamCompletedEventYieldsFinalImage
      , testCase "LLM image edit accepts non-streaming response" testLLMImageEditAcceptsNonStreamingResponse
      , testCase "LLM image edit rejects expired media references" testLLMImageEditRejectsExpiredMediaRef
      , testCase "LLM image stream ignores partial event without final image" testLLMImageStreamIgnoresPartialEventWithoutFinalImage
      , testCase "LLM log JSON truncates base64 image payloads" testLLMLogJsonTruncatesBase64ImagePayloads
      , testCase "LLM streaming effect preserves yielded chunks" testLLMStreamingEffectPreservesYieldedChunks
      , testCase "empty chat reply sends a zero-width space" testEmptyChatReplySendsZeroWidthSpace
      , testCase "empty streaming chunks are ignored" testEmptyStreamingChunksAreIgnored
      , testCase "chat streaming chunks replies and yields updates" testChatStreamingChunksRepliesAndYieldsUpdates
      , testCase "editable segmented replies open a new tail after tool messages" testEditableSegmentedRepliesOpenNewTail
      , testCase "segmented replies flush final open segment" testSegmentedRepliesFlushFinalOpenSegment
      , testCase "editable chat streaming splits long replies and yields aliases" testEditableChatStreamingSplitsLongReplies
      , testCase "UTF-8 chat limits preserve code points in sends and edits" testUtf8ChatLimits
      , testCase "chunked active thread aliases every sent reply" testChunkedActiveThreadAliasesEverySentReply
      , testCase "halt command cancels active run for current thread message" testHaltCommandCancelsCurrentThreadMessage
      , testCase "deleting a bot reply halts its active run" testDeletingBotReplyHaltsActiveRun
      , testCase "halt command prefers replied thread message over current message" testHaltCommandPrefersRepliedThreadMessage
      , testCase "halt command requires prompt sender or superuser" testHaltCommandRequiresOwnerOrSuperuser
      , testCase "active thread is listed before a platform reply exists" testActiveThreadWithoutPlatformReply
      , testCase "active thread ids are stable and chat scoped" testActiveThreadIdsAreStableAndChatScoped
      , testCase "active thread steering is FIFO, aliased, and closed atomically" testActiveThreadSteeringLifecycle
      , testCase "console session steering does not require replies" testConsoleSessionSteering
      , testCase "console restores only the requested durable session" testConsoleRestoresRequestedSession
      , testCase "fetch_url max_uses limits fetch calls" testWebFetchMaxUsesLimitsCalls
      , testCase "thread replies keep parent and child snapshots" testThreadRepliesKeepSnapshots
      , testCase "root run outputs share one persisted thread" testRootRunOutputsShareThread
      , testCase "thread branches do not overwrite siblings" testThreadBranchesDoNotOverwriteSiblings
      , testCase "thread lookup is scoped by chat" testThreadLookupIsScopedByChat
      , testCase "thread branches persist through SQLite reload" testThreadBranchesPersistThroughSQLiteReload
      , testCase "concurrent thread stores allocate distinct ids" testConcurrentThreadStoresAllocateDistinctIds
      , testCase "thread cache miss loads evicted parent from SQLite" testThreadCacheMissLoadsEvictedParent
      , testCase "thread storage omits large tool results" testThreadStorageOmitsLargeToolResults
      , testCase "transcript omits base64 generated image context" testTranscriptOmitsBase64GeneratedImageContext
      , testCase "LLM request omits base64 generated image context" testLLMRequestOmitsBase64GeneratedImageContext
      , testCase "transcript JSON remains list compatible" testTranscriptJsonRemainsListCompatible
      , testCase "memory tool manages current sender memory" testMemoryToolManagesCurrentSenderMemory
      , testCase "memory tool manages current chat memory" testMemoryToolManagesCurrentChatMemory
      , testCase "memory tool enforces non-superuser length limit" testMemoryToolEnforcesLengthLimit
      , testCase "memory commit messages are short single-line subjects" testMemoryCommitMessageValidation
      , testCase "memory update rolls back when git commit fails" testMemoryUpdateRollsBackOnCommitFailure
      , testCase "run_bash captures stdout and stderr" testRunBashCapturesStdoutAndStderr
      , testCase "run_bash rejects invalid working directories" testRunBashRejectsInvalidWorkingDirectories
      , testCase "run_bash kills timed out process" testRunBashKillsTimedOutProcess
      , testCase "run_bash accepts large timeouts without wrapping" testRunBashLargeTimeout
      , testCase "run_bash kills process group when cancelled" testRunBashKillsProcessGroupWhenCancelled
      , testCase "LLM response timeout summary is concise" testLLMResponseTimeoutSummaryIsConcise
      , testCase "LLM exception summary describes LLM errors" testLLMExceptionSummaryDescribesLLMErrors
      , testCase "LLM status error summary is concise" testLLMStatusErrorSummaryIsConcise
      , testCase "DeepSeek results use model summaries and reject malformed responses" testDeepSeekResults
      , testCase "DeepSeek query limit counts Unicode characters" testDeepSeekQueryLimit
      , testCase "agent failure summarizes Req HTTP errors" testAgentFailureSummarizesReqHttpErrors
      ]

testToolArgumentDSL :: IO ()
testToolArgumentDSL = do
  let definition :: BotTool (Eff '[])
      definition =
        AgentTool.withDescription "Echo a value."
        $ AgentTool.tool "echo"
            ( (AgentTool.requiredArgument
                ("value", Aeson.object ["type" Aeson..= ("string" :: Text)])
                :: AgentTool.ToolArgument Text)
            , AgentTool.withDefault (2 :: Int)
                (AgentTool.optionalArgument
                  ("count", Aeson.object ["type" Aeson..= ("integer" :: Text)]))
            )
            \value count -> do
              context <- BotTools.askToolContext
              metadata <- BotTools.askToolCallMetadata
              let command = context.askCommand
                  runId = metadata.agentRunId
              pure (Agent.toolText [i|#{value}:#{count}:#{command}:#{runId}|])
      (schema, valid, invalid) = runPureEff do
        resolvedSchema <- AgentTool.resolveToolSchema definition agentContext (startWithUser "test") 0
        runner <- AgentTool.startTool definition agentContext
        validResult <- runner testToolCallMetadata (Aeson.object ["value" Aeson..= ("ok" :: Text)])
        invalidResult <- runner testToolCallMetadata (Aeson.object [])
        pure (resolvedSchema, validResult, invalidResult)
      encodedSchema = jsonText schema
  assertBool "schema includes the required field" ("\"required\":[\"value\"]" `Text.isInfixOf` encodedSchema)
  assertBool "schema includes the optional field" ("\"count\"" `Text.isInfixOf` encodedSchema)
  AgentTypes.toolResultContent valid @?= "ok:2:!ask:agent-test"
  assertBool "the same argument spec rejects missing required input" ("value" `Text.isInfixOf` AgentTypes.toolResultContent invalid)

testDynamicToolVisibilitySnapshot :: IO ()
testDynamicToolVisibilitySnapshot = do
  visible <- IORef.newIORef True
  let definition :: BotTool (Eff '[Concurrent, IOE])
      definition =
        AgentTool.hideUnlessM (\_ _ _ -> liftIO (IORef.readIORef visible))
        . AgentTool.withDescription "Dynamically visible."
        $ AgentTool.tool "dynamic" AgentTool.noArguments
            (pure (Agent.toolText "ran"))
      call = toolCall "call-1" "dynamic" (Aeson.object [])
  (initialSchemas, beforeRefresh, refreshedSchemas, afterRefresh) <-
    runEff $ runConcurrent do
      running <- ToolRegistry.startToolRun agentContext definition
      initialSchemas <- ToolRegistry.resolveToolSchemas (startWithUser "test") 0 [running]
      liftIO (IORef.writeIORef visible False)
      beforeRefresh <- ToolRegistry.runToolCall agentContext testToolCallMetadata [definition] [running] call
      refreshedSchemas <- ToolRegistry.resolveToolSchemas (startWithUser "test") 1 [running]
      afterRefresh <- ToolRegistry.runToolCall agentContext testToolCallMetadata [definition] [running] call
      pure (initialSchemas, beforeRefresh, refreshedSchemas, afterRefresh)
  map (.name) initialSchemas @?= ["dynamic"]
  AgentTypes.toolResultContent beforeRefresh @?= "ran"
  assertBool "the next turn hides the tool" (null refreshedSchemas)
  assertBool "hidden tool calls are rejected after the next schema snapshot" ("Unknown tool" `Text.isInfixOf` AgentTypes.toolResultContent afterRefresh)

testPythonNestedRegistryDispatch :: IO ()
testPythonNestedRegistryDispatch = do
  visible <- IORef.newIORef True
  nestedResults <- IORef.newIORef Nothing
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("compose" :: Text)])]
    , chatAnswer "done" []
    ]
  let dynamicTool :: BotTool (Eff AgentStack)
      dynamicTool =
        AgentTool.hideUnlessM (\_ _ _ -> liftIO (IORef.readIORef visible))
        . AgentTool.withDescription "Visible for the frozen model turn."
        $ AgentTool.tool "python_dynamic" AgentTool.noArguments (pure (Agent.toolText "{\"value\":42}"))
      deniedTool :: BotTool (Eff AgentStack)
      deniedTool =
        AgentTool.allowWhen (const False)
        . AgentTool.withDescription "Denied in this context."
        $ AgentTool.tool "python_denied" AgentTool.noArguments (pure (Agent.toolText "must-not-run"))
      interpreter runTools _ _ _ = do
        liftIO (IORef.writeIORef visible False)
        results <- runTools 1
          ( PythonProgram.PythonToolCall "python_dynamic" "{}"
          :| [PythonProgram.PythonToolCall "python_denied" "{}"]
          )
        liftIO (IORef.writeIORef nestedResults (Just results))
        pure (PythonProgram.PythonCompleted "nested complete")
  transcript <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, dynamicTool, deniedTool]
    timings <- ToolTiming.newToolTimings
    let pythonRuntime = ToolTiming.withToolTiming Clock.monotonicNanoseconds timings (PythonMiddleware.withPythonRunner interpreter runtime)
    _outputs S.:> result <- S.toList (Agent.agentStream pythonRuntime (startWithEnabledTools ["special"] "compose"))
    pure result.transcript
  Just (dynamicResult :| [deniedResult]) <- IORef.readIORef nestedResults
  AgentTypes.toolResultContent dynamicResult @?= "{\"value\":42}"
  Aeson.eitherDecodeStrict' (TextEncoding.encodeUtf8 (AgentTypes.toolResultContent dynamicResult))
    @?= Right (Aeson.object ["value" Aeson..= (42 :: Int)])
  fmap (.category) (AgentTypes.toolResultFailure deniedResult) @?= Just AgentTypes.PermissionDenied
  assertTimedToolOutputs transcript ["nested complete"]
  assertBool "nested calls must not add assistant/tool transcript entries" $
    null
      [ call
      | message <- Foldable.toList transcript.messages
      , call <- message.toolCalls
      , "/python/" `Text.isInfixOf` call.id
      ]

testPythonConfiguration :: IO ()
testPythonConfiguration = do
  let disabledPython = AgentTypes.defaultPythonConfig{AgentTypes.enabled = False}
      configuredPython = AgentTypes.PythonConfig
        { enabled = True
        , wallTimeoutSeconds = 7
        , cpuSeconds = 5
        , memoryMiB = 96
        , maxToolCalls = 3
        }
      configuredContext = agentContext
        { Agent.toolConfig = Agent.defaultToolConfig{AgentTypes.python = configuredPython}
        }
      disabledContext = agentContext
        { Agent.toolConfig = Agent.defaultToolConfig{AgentTypes.python = disabledPython}
        }
      tool = PythonTools.runPythonTool :: BotTool (Eff '[IOE])
  assertBool "disabled Python config hides py" (not (AgentTool.toolAllowed tool disabledContext))
  schema <- runEff $ AgentTool.resolveToolSchema tool configuredContext (startWithUser "") 0
  let description = foldMap (.description) schema
  assertBool "py description uses configured limits" $
    "Limits: 7 s wall, 5 s CPU, 96 MiB memory, 3 nested calls, and 16 calls per batch."
      `Text.isInfixOf` description

testPythonActionMiddlewareMetadata :: IO ()
testPythonActionMiddlewareMetadata = do
  observedMetadata <- IORef.newIORef ([] :: [Agent.ToolCallMetadata])
  observedOwners <- IORef.newIORef ([] :: [Maybe Concurrency.Handle])
  nestedResults <- IORef.newIORef ([] :: [[Agent.ToolResult]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "root-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("root" :: Text)])]
    , chatAnswer "root finished" []
    , chatAnswer "" [toolCall "enable-python" AgentTool.toolEnableName (Aeson.object ["tags" Aeson..= (["special"] :: [Text])])]
    , chatAnswer "" [toolCall "child-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("child" :: Text)])]
    , chatAnswer "child finished" []
    ]
  let configuredPython = AgentTypes.defaultPythonConfig{AgentTypes.maxToolCalls = 1}
      configuredContext = agentContext
        { Agent.toolConfig = Agent.defaultToolConfig{AgentTypes.python = configuredPython}
        }
      markerTool :: BotTool (Eff AgentStack)
      markerTool = AgentTool.withDescription "Records action-level Python metadata." $
        AgentTool.tool "python_metadata_marker" AgentTool.noArguments do
          metadata <- BotTools.askToolCallMetadata
          liftIO $ IORef.modifyIORef' observedMetadata (<> [metadata])
          pure (Agent.toolText "recorded")
      interpreter runTools _message resourceOwner _request = do
        successful <- runTools 1 (PythonProgram.PythonToolCall "python_metadata_marker" "{}" :| [])
        exhausted <- runTools 2 (PythonProgram.PythonToolCall "python_metadata_marker" "{}" :| [])
        liftIO $ do
          IORef.modifyIORef' observedOwners (<> [resourceOwner])
          IORef.modifyIORef' nestedResults (<> [toList successful <> toList exhausted])
        pure (PythonProgram.PythonCompleted "python complete")
      descendantMetadata = testToolCallMetadata
        { Agent.agentRunId = "agent-parent"
        , AgentTypes.originRunId = "agent-root"
        }
  runAgentWith answers (ChatMock Nothing Nothing Nothing) $
    PythonMiddleware.withPythonMiddleware interpreter do
      runtime <- startTestRuntime 3 configuredContext [PythonTools.runPythonTool, markerTool]
      AgentEffect.withRun runtime \configured ->
        void . S.toList $ Agent.agentStream configured (startWithEnabledTools ["special"] "run root Python")
      let subagentTool = SubAgentTools.subagentTool [MetaTools.toolEnableTool, PythonTools.runPythonTool, markerTool]
      subagentRun <- AgentTool.startTool subagentTool configuredContext
      created <- subagentRun descendantMetadata $
        Aeson.object
          [ "op" Aeson..= ("create" :: Text)
          , "name" Aeson..= ("python-child" :: Text)
          , "system_prompt" Aeson..= ("Use Python." :: Text)
          , "tools" Aeson..= ([PythonTools.runPythonToolName, "python_metadata_marker"] :: [Text])
          , "ttl_minutes" Aeson..= (5 :: Int)
          ]
      let resourceId = fromMaybe (error "missing Python subagent id") $
            Text.stripPrefix "Subagent created: " (AgentTypes.toolResultContent created)
      sent <- subagentRun descendantMetadata $
        Aeson.object
          [ "op" Aeson..= ("send" :: Text)
          , "resource" Aeson..= resourceId
          , "prompt" Aeson..= ("run child Python" :: Text)
          ]
      liftIO $ AgentTypes.toolResultContent sent @?= "Prompt sent."
      workers <- Concurrency.list
      let worker = fromMaybe (error "missing Python subagent worker") $
            find ((== "subagent") . (.label)) workers.entries
      Concurrency.await Concurrency.Handle{handleId = worker.id}
  [rootMetadata, childMetadata] <- IORef.readIORef observedMetadata
  [rootOwner, childOwner] <- IORef.readIORef observedOwners
  rootMetadata.agentRunId @?= rootMetadata.originRunId
  rootMetadata.resourceOwner @?= Nothing
  rootOwner @?= Nothing
  childMetadata.originRunId @?= "agent-root"
  assertBool "managed child receives its own run id" (childMetadata.agentRunId /= descendantMetadata.agentRunId)
  assertBool "managed child metadata owns resources through its worker" (isJust childMetadata.resourceOwner)
  childOwner @?= childMetadata.resourceOwner
  results <- IORef.readIORef nestedResults
  length results @?= 2
  for_ results \case
    [successful, exhausted] -> do
      AgentTypes.toolResultContent successful @?= "recorded"
      fmap (.category) (AgentTypes.toolResultFailure exhausted) @?= Just AgentTypes.BudgetExhausted
    other -> assertFailure [i|expected successful and exhausted nested results, got #{length other}|]

testPythonResourceContinuation :: IO ()
testPythonResourceContinuation = do
  seen <- IORef.newIORef ([] :: [Text])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("compose" :: Text)])]
    , chatAnswer "continued once" []
    ]
  let nestedTool :: BotTool (Eff AgentStack)
      nestedTool = AgentTool.withDescription "Records protocol dispatch." $
        AgentTool.tool "python_protocol_marker" AgentTool.noArguments do
          liftIO $ IORef.modifyIORef' seen (<> ["ran"])
          pure (Agent.toolText "nested result")
  transcript <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    let interpreter runTools _request _outerCall _pythonRequest = do
          results <- runTools 1 (PythonProgram.PythonToolCall "python_protocol_marker" "{}" :| [])
          liftIO $ AgentTypes.toolResultContent (head results) @?= "nested result"
          pure (PythonProgram.PythonCompleted "resource complete")
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, nestedTool]
    timings <- ToolTiming.newToolTimings
    let configured = ToolTiming.withToolTiming Clock.monotonicNanoseconds timings (PythonMiddleware.withPythonRunner interpreter runtime)
    _outputs S.:> result <- S.toList $ Agent.agentStream
      configured
      (startWithEnabledTools ["special"] $ Text.unlines
        [ "import cosmobot"
        , "result = cosmobot.run_tool('python_protocol_marker', {})"
        , "assert result['content'] == 'nested result'"
        , "cosmobot.complete('resource complete')"
        ])
    pure result.transcript
  IORef.readIORef seen >>= (@?= ["ran"])
  assertTimedToolOutputs transcript ["resource complete"]
  assertBool "the existing continuation consumed the second model answer" . null =<< IORef.readIORef answers

testPythonRejectsProgramControls :: IO ()
testPythonRejectsProgramControls = do
  started <- IORef.newIORef (0 :: Int)
  observed <- IORef.newIORef ([] :: [Agent.ToolResult])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("controls" :: Text)])]
    , chatAnswer "done" []
    ]
  let markerTool :: BotTool (Eff AgentStack)
      markerTool =
        AgentTool.withDescription "Records dispatch."
        $ AgentTool.tool "python_marker" AgentTool.noArguments do
            liftIO $ IORef.atomicModifyIORef' started (\count -> (count + 1, ()))
            pure (Agent.toolText "ran")
      controls = ["py", "tool_enable", "capture_continuation", "resume_continuation"]
      interpreter runTools _ _ _ = do
        results <- forM (zip [1 ..] controls) \(rpcId, control) ->
          runTools rpcId
            ( PythonProgram.PythonToolCall "python_marker" "{}"
            :| [PythonProgram.PythonToolCall control "{}"]
            )
        liftIO (IORef.writeIORef observed (concatMap toList results))
        pure (PythonProgram.PythonCompleted "controls rejected")
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, markerTool]
    void . S.toList $ Agent.agentStream
      (PythonMiddleware.withPythonRunner interpreter runtime)
      (startWithEnabledTools ["special"] "reject controls")
  IORef.readIORef started >>= (@?= 0)
  results <- IORef.readIORef observed
  length results @?= 8
  assertBool "every rejected batch member receives the same argument failure" $
    all
      (maybe False (\failure -> failure.category == AgentTypes.PermanentArgumentError && "program-control" `Text.isInfixOf` failure.userMessage) . AgentTypes.toolResultFailure)
      results

testPythonNestedIdsAndBudget :: IO ()
testPythonNestedIdsAndBudget = do
  started <- IORef.newIORef (0 :: Int)
  observed <- IORef.newIORef Nothing
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("budget" :: Text)])]
    , chatAnswer "done" []
    ]
  let markerTool :: BotTool (Eff AgentStack)
      markerTool =
        AgentTool.withDescription "Counts nested dispatch."
        $ AgentTool.tool "python_budgeted" AgentTool.noArguments do
            liftIO $ IORef.atomicModifyIORef' started (\count -> (count + 1, ()))
            pure (Agent.toolText "ran")
      batch = PythonProgram.PythonToolCall "python_budgeted" "{}" :| replicate 15 (PythonProgram.PythonToolCall "python_budgeted" "{}")
      finalBatch = PythonProgram.PythonToolCall "python_budgeted" "{}" :| replicate 13 (PythonProgram.PythonToolCall "python_budgeted" "{}")
      interpreter runTools _ _ _ = do
        rejected <- runTools 1
          ( PythonProgram.PythonToolCall "python_budgeted" "{}"
          :| [PythonProgram.PythonToolCall "py" "{}"]
          )
        duplicate <- runTools 1 (PythonProgram.PythonToolCall "python_budgeted" "{}" :| [])
        fullBatches <- traverse (\rpcId -> runTools rpcId batch) (2 :| [3, 4])
        finalResults <- runTools 5 finalBatch
        exhausted <- runTools 6 (PythonProgram.PythonToolCall "python_budgeted" "{}" :| [])
        liftIO (IORef.writeIORef observed (Just (fullBatches <> (finalResults :| []), rejected, duplicate, exhausted)))
        pure (PythonProgram.PythonCompleted "budget checked")
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, markerTool]
    let withIds = runtime
          { AgentCore.aroundToolCall = \turn call context action -> do
              _ <- runtime.aroundToolCall turn call context action
              pure (Agent.toolText call.id)
          }
    void . S.toList $ Agent.agentStream
      (PythonMiddleware.withPythonRunner interpreter withIds)
      (startWithEnabledTools ["special"] "check budget")
  IORef.readIORef started >>= (@?= 62)
  Just (successful, rejected, duplicate :| [], exhausted :| []) <- IORef.readIORef observed
  let returnedIds = map AgentTypes.toolResultContent (concatMap toList (toList successful))
      expectedIds =
        [[i|outer-python/python/#{rpcId}/#{index}|] | rpcId <- [2 :: Int .. 4], index <- [0 :: Int .. 15]]
        <> [[i|outer-python/python/5/#{index}|] | index <- [0 :: Int .. 13]]
  returnedIds @?= expectedIds
  assertBool "synthetic ids are bounded before audit middleware" $
    all ((<= 256) . Text.length) returnedIds
  assertBool "rejected calls consume the independent nested-call budget" $
    all (isJust . AgentTypes.toolResultFailure) rejected
  fmap (.category) (AgentTypes.toolResultFailure duplicate) @?= Just AgentTypes.PermanentArgumentError
  fmap (.category) (AgentTypes.toolResultFailure exhausted) @?= Just AgentTypes.BudgetExhausted

testPythonControlAndNestedScopes :: IO ()
testPythonControlAndNestedScopes = do
  events <- IORef.newIORef ([] :: [Agent.Event])
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("emit" :: Text)])]
    , chatAnswer "done" []
    ]
  let emittingTool :: BotTool (Eff AgentStack)
      emittingTool =
        AgentTool.withDescription "Emits one platform message."
        $ AgentTool.tool "python_emit" AgentTool.noArguments do
            void $ Chat.replyTo testMessage "nested emitted"
            pure (Agent.toolText "nested result")
      largeResult = Text.replicate 5000 "x"
      interpreter runTools _ _ _ = do
        _ :| [] <- runTools 1 (PythonProgram.PythonToolCall "python_emit" "{}" :| [])
        pure (PythonProgram.PythonCompleted largeResult)
      observer event = do
        liftIO $ IORef.modifyIORef' events (<> [event])
        pure $ case event of
          Agent.ToolCallStarted{} -> ObservationTypes.ObservationContext (Just 1)
          _ -> ObservationTypes.emptyObservationContext
  runAgentWith answers (ChatMock (Just replies) (Just "42") Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, emittingTool]
    let observed =
          PythonMiddleware.withPythonRunner interpreter
          . ToolResultCompaction.withToolResultCompaction
          . AgentObservation.withObservation observer AgentTypes.ContextCompaction
          . ToolMiddleware.withToolMessage
          . ToolMiddleware.withToolFailureRecovery
          $ runtime
        sink = Agent.ToolEmittedMessageSink \messageId ->
          liftIO $ IORef.modifyIORef' remembered (<> [messageId])
        program =
          (Agent.withRecordingToolSelfMessages \_ body _ ->
            liftIO $ IORef.modifyIORef' recorded (<> [body]))
          . Agent.withLinkingToolEmittedMessagesToThread sink
          $ observed
    void . S.toList $ Agent.agentStream program (startWithEnabledTools ["special"] "compose and emit")
  allEvents <- IORef.readIORef events
  let lifecycle = toolLifecycle allEvents
  lifecycle @?=
    [ ("started", "outer-python", "py")
    , ("started", "outer-python/python/1/0", "python_emit")
    , ("finished", "outer-python/python/1/0", "python_emit")
    , ("finished", "outer-python", "py")
    ]
  let finishedResults =
        [ (toolName, result)
        | Agent.ToolCallFinished{toolName, result} <- allEvents
        ]
      finishedResult name = snd <$> find ((== name) . fst) finishedResults
  finishedResult "python_emit" @?= Just "nested result"
  assertBool "outer control result should use the normal audit compaction view" $
    maybe False ("[tool result omitted;" `Text.isPrefixOf`) (finishedResult "py")
  IORef.readIORef recorded >>= (@?= ["nested emitted"])
  IORef.readIORef remembered >>= (@?= [Just "42"])
  IORef.readIORef replies >>= \case
    [emitted] ->
      emitted @?= "nested emitted"
    sent ->
      assertFailure [i|expected only the nested message, got #{show sent :: String}|]
  where
    toolLifecycle :: [Agent.Event] -> [(Text, Text, Text)]
    toolLifecycle = mapMaybe \case
      Agent.ToolCallStarted{toolCall = call} ->
        Just ("started", call.id, call.name)
      Agent.ToolCallFinished{toolCallId, toolName} ->
        Just ("finished", toolCallId, toolName)
      _ ->
        Nothing

testPythonMalformedControlLifecycle :: IO ()
testPythonMalformedControlLifecycle = do
  events <- IORef.newIORef ([] :: [Agent.Event])
  replies <- IORef.newIORef ([] :: [Text])
  interpreterEntries <- IORef.newIORef (0 :: Int)
  answers <- IORef.newIORef
    [ chatAnswer ""
        [LLM.ToolCall "outer-malformed" PythonTools.runPythonToolName "[]"]
    , chatAnswer "done" []
    ]
  let interpreter _ _ _ _ = do
        liftIO $ IORef.modifyIORef' interpreterEntries (+ 1)
        pure (PythonProgram.PythonCompleted "must not enter")
      observer event = do
        liftIO $ IORef.modifyIORef' events (<> [event])
        pure $ case event of
          Agent.ToolCallStarted{} -> ObservationTypes.ObservationContext (Just 1)
          _ -> ObservationTypes.emptyObservationContext
  runAgentWith answers (ChatMock (Just replies) (Just "42") Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool]
    let program =
          PythonMiddleware.withPythonRunner interpreter
          . ToolResultCompaction.withToolResultCompaction
          . AgentObservation.withObservation observer AgentTypes.ContextCompaction
          . ToolMiddleware.withToolMessage
          . ToolMiddleware.withToolFailureRecovery
          $ runtime
    void . S.toList $ Agent.agentStream program (startWithEnabledTools ["special"] "malformed")
  IORef.readIORef interpreterEntries >>= (@?= 0)
  lifecycle <- mapMaybe controlLifecycle <$> IORef.readIORef events
  lifecycle @?=
    [ ("started", "outer-malformed", "py")
    , ("finished:permanent_argument_error", "outer-malformed", "py")
    ]
  sent <- IORef.readIORef replies
  sent @?= []
  where
    controlLifecycle :: Agent.Event -> Maybe (Text, Text, Text)
    controlLifecycle = \case
      Agent.ToolCallStarted{toolCall = call} ->
        Just ("started", call.id, call.name)
      Agent.ToolCallFinished{toolCallId, toolName, status} ->
        Just ("finished:" <> status, toolCallId, toolName)
      _ ->
        Nothing

testPythonMixedBatchHasNoCallSideEffects :: IO ()
testPythonMixedBatchHasNoCallSideEffects = do
  controlScopes <- IORef.newIORef (0 :: Int)
  ordinaryScopes <- IORef.newIORef (0 :: Int)
  interpreterEntries <- IORef.newIORef (0 :: Int)
  markerRuns <- IORef.newIORef (0 :: Int)
  answers <- IORef.newIORef
    [ chatAnswer ""
        [ toolCall "outer-python" PythonTools.runPythonToolName (Aeson.object ["code" Aeson..= ("mixed" :: Text)])
        , toolCall "ordinary" "python_marker" (Aeson.object [])
        ]
    , chatAnswer "done" []
    ]
  let markerTool :: BotTool (Eff AgentStack)
      markerTool =
        AgentTool.withDescription "Must not run in a mixed control batch."
        $ AgentTool.tool "python_marker" AgentTool.noArguments do
            liftIO $ IORef.modifyIORef' markerRuns (+ 1)
            pure (Agent.toolText "ran")
      interpreter _ _ _ _ = do
        liftIO $ IORef.modifyIORef' interpreterEntries (+ 1)
        pure (PythonProgram.PythonCompleted "must not enter")
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 3 agentContext [PythonTools.runPythonTool, markerTool]
    let counted = runtime
          { AgentCore.aroundControlCall = \_ _ _ action ->
              liftIO (IORef.modifyIORef' controlScopes (+ 1)) >> action
          , AgentCore.aroundToolCall = \_ _ _ action ->
              liftIO (IORef.modifyIORef' ordinaryScopes (+ 1)) >> action
          }
    void . S.toList $ Agent.agentStream
      (PythonMiddleware.withPythonRunner interpreter counted)
      (startWithEnabledTools ["special"] "reject mixed")
  traverse_ (>>= (@?= 0)) [IORef.readIORef controlScopes, IORef.readIORef ordinaryScopes, IORef.readIORef interpreterEntries, IORef.readIORef markerRuns]

testToolTagsEnabledFromTranscript :: IO ()
testToolTagsEnabledFromTranscript = do
  let alwaysTool :: BotTool (Eff '[Concurrent, IOE])
      alwaysTool =
        AgentTool.withDescription "Always available."
        $ AgentTool.tool "always_test" AgentTool.noArguments (pure (Agent.toolText "always"))
      chatTool :: BotTool (Eff '[Concurrent, IOE])
      chatTool =
        AgentTool.tagged [chatTag]
        . AgentTool.withDescription "Chat tool."
        $ AgentTool.tool "chat_test" AgentTool.noArguments (pure (Agent.toolText "chat"))
      workTool :: BotTool (Eff '[Concurrent, IOE])
      workTool =
        AgentTool.tagged [workTag]
        . AgentTool.withDescription "Work tool."
        $ AgentTool.tool "work_test" AgentTool.noArguments (pure (Agent.toolText "work"))
      definitions = [MetaTools.toolEnableTool, alwaysTool, chatTool, workTool]
      chatEnabled = startWithEnabledTools ["chat"] "continue"
      reloaded =
        fromRight (error "failed to reload enabled-tool transcript")
          (Aeson.eitherDecode (Aeson.encode chatEnabled))
  (initialSchemas, chatSchemas, reloadedSchemas, invalidSchemas, initialGroups, chatGroups) <-
    runEff $ runConcurrent do
      running <- traverse (ToolRegistry.startToolRun agentContext) definitions
      initialSchemas <- ToolRegistry.resolveToolSchemas (startWithUser "hello") 0 running
      chatSchemas <- ToolRegistry.resolveToolSchemas chatEnabled 1 running
      reloadedSchemas <- ToolRegistry.resolveToolSchemas reloaded 2 running
      invalidSchemas <- ToolRegistry.resolveToolSchemas (startWithEnabledTools ["unknown"] "continue") 3 running
      pure
        ( initialSchemas
        , chatSchemas
        , reloadedSchemas
        , invalidSchemas
        , ToolRegistry.enabledToolGroups (startWithUser "hello") running
        , ToolRegistry.enabledToolGroups chatEnabled running
        )
  map (.name) initialSchemas @?= ["tool_enable", "always_test"]
  map (.name) chatSchemas @?= ["tool_enable", "always_test", "chat_test"]
  map (.name) reloadedSchemas @?= map (.name) chatSchemas
  map (.name) invalidSchemas @?= map (.name) initialSchemas
  initialGroups @?= [("essential", 2)]
  chatGroups @?= [("essential", 2), ("chat", 1)]
  let enableSchema = fromMaybe (error "missing tool_enable schema") (find ((== "tool_enable") . (.name)) initialSchemas)
      description = enableSchema.description
      parameters = jsonText enableSchema.parameters
  assertBool "description encourages one early enable call" ("as early as possible" `Text.isInfixOf` description)
  assertBool "description lists chat tools" (all (`Text.isInfixOf` description) ["chat:", "chat_test"])
  assertBool "description lists work tools" (all (`Text.isInfixOf` description) ["work:", "work_test"])
  assertBool "parameters enumerate available tags" (all (`Text.isInfixOf` parameters) ["\"chat\"", "\"work\""])

testScheduleToolCreatesQueryableSchedule :: IO ()
testScheduleToolCreatesQueryableSchedule = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "schedule" (Aeson.object ["op" Aeson..= ("create" :: Text), "delay_seconds" Aeson..= (60 :: Int), "prompt" Aeson..= ("check oven" :: Text), "recurring" Aeson..= True])]
    , chatAnswer "" [toolCall "call-2" "schedule" (Aeson.object ["op" Aeson..= ("list" :: Text)])]
    , chatAnswer "" [toolCall "call-3" "schedule" (Aeson.object ["op" Aeson..= ("delete" :: Text), "schedule_id" Aeson..= (1 :: Integer)])]
    , chatAnswer "scheduled" []
    ]
  (answer, transcript, schedules) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    result <- runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "remind me")
    pending <- Scheduler.listScheduledMessages testMessage
    pure (fst result, snd result, pending)
  answer @?= "scheduled"
  assertBool "delete removes the schedule" (null schedules)
  let output = Text.unlines (toolOutputs transcript)
  assertBool "list output includes scheduled prompt" ("check oven" `Text.isInfixOf` output)
  assertBool "list output identifies recurring schedules" ("\"recurring\":true" `Text.isInfixOf` output)
  assertBool "delete output confirms removal" ("Schedule 1 has been removed." `Text.isInfixOf` output)

testScheduledActionContinuesSourceThread :: IO ()
testScheduledActionContinuesSourceThread = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-enable" "tool_enable" (Aeson.object ["tags" Aeson..= ["work" :: Text]])]
    , chatAnswer "" [toolCall "call-schedule" "schedule" (Aeson.object
        [ "op" Aeson..= ("create" :: Text)
        , "delay_seconds" Aeson..= (0 :: Int)
        , "prompt" Aeson..= ("check oven" :: Text)
        , "recurring" Aeson..= False
        ])]
    , chatAnswer "source complete" []
    , chatAnswer "triggered" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  replies <- IORef.newIORef ([] :: [Text])
  _ <- runAgentCapturingMessages captured answers (ChatMock (Just replies) (Just "scheduled-reply") Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
    scheduled <- ApplicationScheduler.linkToSourceThread threads
      . fromMaybe (error "expected scheduled message")
      =<< S.head_ Scheduler.scheduledMessages
    liftIO $ scheduled.text @?= "check oven"
    liftIO $ scheduled.replyToMessageId @?= Just "scheduled-reply"
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads scheduled
  requests <- IORef.readIORef captured
  case reverse requests of
    continued : _ -> do
      assertElem "source complete" (chatMessageTextsByRole "assistant" continued)
      assertElem "20001 (@20001): check oven" (chatMessageTextsByRole "user" continued)
    [] ->
      assertFailure "expected scheduled LLM request"

testAcpClientFileToolsAreAcpOnly :: IO ()
testAcpClientFileToolsAreAcpOnly = do
  let readTool = FileTools.acpReadClientFileTool :: BotTool (Eff AgentStack)
      writeTool = FileTools.acpWriteClientFileTool :: BotTool (Eff AgentStack)
      acpContext = agentContext{Agent.message = testMessage{platform = PlatformACP, chatAliases = ["session-1"]}}
  AgentTool.toolName readTool @?= "acp_read_client_file"
  AgentTool.toolName writeTool @?= "acp_write_client_file"
  assertBool "read tool should be hidden outside ACP" (not (AgentTool.toolAllowed readTool agentContext))
  assertBool "write tool should be hidden outside ACP" (not (AgentTool.toolAllowed writeTool agentContext))
  assertBool "read tool should be visible for ACP" (AgentTool.toolAllowed readTool acpContext)
  assertBool "write tool should be visible for ACP" (AgentTool.toolAllowed writeTool acpContext)

testResourceToolNames :: IO ()
testResourceToolNames = do
  answers <- IORef.newIORef []
  created <- IORef.newIORef ([] :: [Maybe Text])
  runAgentWith answers (ChatMock Nothing Nothing Nothing) $
    interpose (\env -> \case
        ResourceEffect.Create _ _ _ name _ -> do
          liftIO $ IORef.modifyIORef' created (<> [name])
          pure (Right (fromMaybe "unexpected-generated-name" name))
        request -> passthrough env request) $
      for_ [ (SandboxTools.sandboxTool, "op", [])
           , (WorkspaceTools.workspaceTool, "action", ["id" Aeson..= ("work" :: Text), "goal" Aeson..= ("test" :: Text)])
           , (SubAgentTools.subagentTool [], "op", [])
           ] \(definition, operationKey, extra) -> do
        run <- AgentTool.startTool definition superuserContext
        let args name = Aeson.object $
              [operationKey Aeson..= ("create" :: Text), "ttl_minutes" Aeson..= (5 :: Int)]
                <> extra <> maybe [] (\value -> ["name" Aeson..= value]) name
        for_ [Nothing, Just Aeson.Null, Just (Aeson.String ""), Just (Aeson.String "  "), Just (Aeson.Number 42)] \name -> do
          result <- run testToolCallMetadata (args name)
          liftIO $ assertBool (show (AgentTool.toolName definition, name, AgentTypes.toolResultContent result)) (isJust (AgentTypes.toolResultFailure result))
        result <- run testToolCallMetadata (args (Just (Aeson.String "named-worker")))
        liftIO do
          AgentTypes.toolResultFailure result @?= Nothing
          assertBool "supplied name is returned" ("named-worker" `Text.isInfixOf` AgentTypes.toolResultContent result)
  observed <- IORef.readIORef created
  observed @?= replicate 3 (Just "named-worker")

testTerminalAndSandboxToolScopes :: IO ()
testTerminalAndSandboxToolScopes = do
  answers <- IORef.newIORef []
  let terminalTool = TerminalTools.terminalTool :: BotTool (Eff AgentStack)
      sandboxTool = SandboxTools.sandboxTool :: BotTool (Eff AgentStack)
      trustedBashTool = runBashTool :: BotTool (Eff AgentStack)
      workspaceTool = WorkspaceTools.workspaceTool :: BotTool (Eff AgentStack)
      acpContext = agentContext{Agent.message = testMessage{platform = PlatformACP, chatAliases = ["session-1"]}}
      missingIdentity = agentContext{Agent.message = testMessage{senderId = Nothing}}
  (sandboxSchema, workspaceSchema, trustedBashSchema) <-
    runAgentWith answers (ChatMock Nothing Nothing Nothing) do
      (,,)
        <$> encodedToolParameters sandboxTool
        <*> encodedToolParameters workspaceTool
        <*> encodedToolParameters trustedBashTool
  AgentTool.toolName terminalTool @?= "terminal"
  assertBool "terminal tool should be hidden outside ACP" (not (AgentTool.toolAllowed terminalTool agentContext))
  assertBool "terminal tool should be visible for ACP" (AgentTool.toolAllowed terminalTool acpContext)
  AgentTool.toolName sandboxTool @?= "sandbox"
  assertBool "sandbox bash schema should require a script" ("\"script\"" `Text.isInfixOf` sandboxSchema)
  assertBool "sandbox create schema should expose ttl_minutes" ("ttl_minutes" `Text.isInfixOf` sandboxSchema)
  assertBool "sandbox schema should expose media copies" (all (`Text.isInfixOf` sandboxSchema) ["file_to_media", "media_to_file"])
  assertBool "sandbox bash schema should not expose command ids" (not ("command_id" `Text.isInfixOf` sandboxSchema))
  assertBool "sandbox bash schema should not expose async actions" (not ("\"action\"" `Text.isInfixOf` sandboxSchema))
  assertBool "run_bash schema should not expose sandboxes" (not ("sandbox" `Text.isInfixOf` trustedBashSchema))
  assertBool "sandbox tool should be visible to non-superusers" (AgentTool.toolAllowed sandboxTool agentContext)
  assertBool "sandbox tool should require resource identity" (not (AgentTool.toolAllowed sandboxTool missingIdentity))
  AgentTool.toolName workspaceTool @?= "workspace"
  assertBool "workspace create schema should expose ttl_minutes" ("ttl_minutes" `Text.isInfixOf` workspaceSchema)
  assertBool "workspace should be hidden from non-superusers" (not (AgentTool.toolAllowed workspaceTool agentContext))
  assertBool "workspace should be visible to superusers" (AgentTool.toolAllowed workspaceTool superuserContext)
  assertBool "workspace should require resource identity" (not (AgentTool.toolAllowed workspaceTool superuserContext{Agent.message = testMessage{senderId = Nothing}}))

testTelegramRequestTool :: IO ()
testTelegramRequestTool = do
  let definition = TelegramTools.telegramRequestTool :: BotTool (Eff '[Telegram.Telegram, IOE])
      admin = superuserContext{Agent.message = testMessage{Message.platform = PlatformTelegram}}
      user = admin{Agent.superuser = False}
      other = admin{Agent.message = testMessage{Message.platform = PlatformMatrix}}
      arguments method = Aeson.object ["method" Aeson..= (method :: Text)]
  assertBool "Telegram admin can use the tool" (AgentTool.toolAllowed definition admin)
  assertBool "ordinary users cannot use the tool" (not (AgentTool.toolAllowed definition user))
  assertBool "other platforms cannot use the tool" (not (AgentTool.toolAllowed definition other))
  calls <- IORef.newIORef ([] :: [(Text, Aeson.Object)])
  runEff . interpret (\_ (Telegram.TelegramCall method parameters) -> do
    liftIO (IORef.modifyIORef' calls ((method, parameters) :))
    if method == "fail"
      then liftIO (Exception.throwIO (Exception.ErrorCall "test API failure"))
      else pure (Aeson.Bool True)) $ do
    run <- AgentTool.startTool definition admin
    result <- run testToolCallMetadata (arguments "getMe")
    liftIO $ AgentTypes.toolResultContent result @?= "true"
    let parameters = Aeson.object ["chat_id" Aeson..= (123 :: Int)]
    sent <- run testToolCallMetadata (Aeson.object ["method" Aeson..= ("getChat" :: Text), "parameters" Aeson..= parameters])
    liftIO $ assertBool "object parameters accepted" (isNothing (AgentTypes.toolResultFailure sent))
    forM_ ["", "../getMe", "https://example.com", "getMe?token=x", "getMe\n"] \method -> do
      rejected <- run testToolCallMetadata (arguments method)
      liftIO $ assertBool "invalid method rejected" (isJust (AgentTypes.toolResultFailure rejected))
    malformed <- run testToolCallMetadata (Aeson.object ["method" Aeson..= ("getMe" :: Text), "parameters" Aeson..= ([] :: [Int])])
    liftIO $ assertBool "non-object parameters rejected" (isJust (AgentTypes.toolResultFailure malformed))
    forM_ [user, other] \context -> do
      denied <- AgentTool.startTool definition context >>= (\invoke -> invoke testToolCallMetadata (arguments "getMe"))
      liftIO $ assertBool "direct invocation checks permission" (isJust (AgentTypes.toolResultFailure denied))
    failed <- run testToolCallMetadata (arguments "fail")
    liftIO $ assertBool "API failure becomes a tool failure" (isJust (AgentTypes.toolResultFailure failed))
  observed <- IORef.readIORef calls
  observed @?= [("fail", mempty), ("getChat", AesonKeyMap.fromList [("chat_id", Aeson.toJSON (123 :: Int))]), ("getMe", mempty)]

testMatrixRequestToolScope :: IO ()
testMatrixRequestToolScope = do
  let tool = MatrixTools.matrixRequestTool :: BotTool (Eff AgentStack)
      matrixAdmin = superuserContext{Agent.message = testMessage{Message.platform = PlatformMatrix}}
      matrixUser = matrixAdmin{Agent.superuser = False}
  assertBool "matrix request is hidden outside Matrix" (not (AgentTool.toolAllowed tool superuserContext))
  assertBool "matrix request is hidden from Matrix non-superusers" (not (AgentTool.toolAllowed tool matrixUser))
  assertBool "matrix request is available to Matrix superusers" (AgentTool.toolAllowed tool matrixAdmin)
  answers <- IORef.newIORef []
  captured <- IORef.newIORef []
  uploads <- IORef.newIORef ([] :: [(FilePath, Text, Text)])
  let info = Media.MediaFileInfo "mf_test_image" "media:mf_test_image" "" "image/png" (Just "original.png") "/cache/test" 4 0 0 True
  runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing)
    $ interpose (\env -> \case
        Media.GetMediaFileInfo "mf_test_image" -> pure (Just info)
        op -> passthrough env op)
    $ interpose (\env -> \case
        Matrix.MatrixUploadFile path name mime -> do
          liftIO $ IORef.modifyIORef' uploads ((path, name, mime) :)
          pure "mxc://example.org/test"
        op -> passthrough env op) do
      run <- AgentTool.startTool tool matrixAdmin
      let upload path mediaId extra = run testToolCallMetadata $ Aeson.object $
            [ "method" Aeson..= ("POST" :: Text)
            , "path" Aeson..= (path :: [Text])
            , "media_id" Aeson..= (mediaId :: Text)
            ] <> extra
          endpoint = ["_matrix", "media", "v3", "upload"]
      success <- upload endpoint "mf_test_image" ["query" Aeson..= Aeson.object ["filename" Aeson..= ("room.png" :: Text)]]
      liftIO $ AgentTypes.toolResultContent success @?= "{\"content_uri\":\"mxc://example.org/test\"}"
      cached <- upload endpoint "media:mf_test_image" []
      liftIO $ AgentTypes.toolResultContent cached @?= AgentTypes.toolResultContent success
      missing <- upload endpoint "media:mf_missing" []
      liftIO $ assertBool "missing media rejected" (isJust (AgentTypes.toolResultFailure missing))
      conflict <- upload endpoint "mf_test_image" ["body" Aeson..= Aeson.Null]
      liftIO $ assertBool "explicit JSON body conflicts with upload" ("either media_id or body" `Text.isInfixOf` AgentTypes.toolResultContent conflict)
      invalid <- upload ["_matrix", "client", "v3", "sync"] "mf_test_image" []
      liftIO $ assertBool "wrong upload endpoint rejected" ("media_id requires POST" `Text.isInfixOf` AgentTypes.toolResultContent invalid)
  IORef.readIORef uploads >>= (@?= [("/cache/test", "original.png", "image/png"), ("/cache/test", "room.png", "image/png")])

testStructuredSubagents :: IO ()
testStructuredSubagents = for_ ["running", "ready", "wait_all", "wait_any", "query", "foreign_wait", "failure", "budget"] \mode -> do
  let explicitlyConsumed = mode `elem` ["wait_all", "wait_any", "query"]
      childFirst = mode `elem` ["ready", "wait_all", "wait_any", "query", "foreign_wait"]
      parentAnswer = chatAnswer "parent provisional" []
      childAnswer = chatAnswer "child evidence" []
  answers <- IORef.newIORef $
    [chatAnswer "" [toolCall "block" "block" (Aeson.object [])]]
      <> (if childFirst then [childAnswer, parentAnswer] else [parentAnswer] <> [childAnswer | mode /= "failure"])
      <> [chatAnswer "parent synthesis" [] | not explicitlyConsumed && mode /= "budget"]
  captured <- IORef.newIORef []
  runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) $ interpose (\env -> \case
      LLM.AskToolsStream _ messages
        | mode == "failure"
        , "child work" `elem` chatMessageTextsByRole "user" messages
        , not (null (chatMessageTextsByRole "tool" messages)) -> throwIO (Exception.ErrorCall "child model failed")
      request -> passthrough env request) do
    started <- MVar.newEmptyMVar
    release <- MVar.newEmptyMVar
    let block = AgentTool.tool "block" AgentTool.noArguments do
          MVar.putMVar started ()
          MVar.takeMVar release
          pure (Agent.toolText "evidence ready")
        tool = SubAgentTools.subagentTool [block]
    completed <- timeout 5_000_000 $
      Agent.withRun (if mode == "budget" then 1 else 4) AgentTypes.ContextCompaction 1000000 agentContext [] \runtime -> do
        runner <- AgentTool.startTool tool agentContext
        let call operation fields = runner runtime.toolCallMetadata
              (Aeson.object (("op" Aeson..= (operation :: Text)) : fields))
        void $ call "create"
          ["ttl_minutes" Aeson..= (5 :: Int), "name" Aeson..= ("worker" :: Text), "system_prompt" Aeson..= ("" :: Text), "tools" Aeson..= (["block"] :: [Text])]
        sent <- call "send" ["resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("child work" :: Text)]
        liftIO $ AgentTypes.toolResultContent sent @?= "Prompt sent."
        MVar.takeMVar started
        when childFirst do
          MVar.putMVar release ()
          workers <- Concurrency.list
          traverse_ (Concurrency.await . Concurrency.Handle . (.id)) (filter (\entry -> entry.label `elem` ["subagent", "grandchild"]) workers.entries)
        when (mode == "foreign_wait") do
          void $ runner runtime.toolCallMetadata{Agent.agentRunId = "unrelated-parent"}
            (Aeson.object ["op" Aeson..= ("wait_all" :: Text), "resources" Aeson..= (["worker"] :: [Text])])
        when explicitlyConsumed do
          result <- if mode == "query"
            then call mode ["resource" Aeson..= ("worker" :: Text)]
            else call mode ["resources" Aeson..= (["worker"] :: [Text])]
          liftIO $ assertBool "explicit wait returns the child result" ("child evidence" `Text.isInfixOf` AgentTypes.toolResultContent result)
        let observed = runtime{AgentCore.aroundControlCall = \turn controlCall context action -> do
              void (MVar.tryPutMVar release ())
              runtime.aroundControlCall turn controlCall context action}
        _ S.:> result <- S.toList (Agent.agentStream observed (startWithUser "parent work"))
        events <- AgentAudit.queryRunAudit runtime.runId
        liftIO do
          result.status @?= if mode == "budget" then "subagent_limit" else "answered"
          unless (mode == "budget") $
            result.finalText @?= if explicitlyConsumed then "parent provisional" else "parent synthesis"
          let waits = [waiting | AgentAudit.AgentAuditRecord{event = AgentAudit.AgentChildrenWait{waiting}} <- events]
          waits @?= if explicitlyConsumed then [] else [True, False]
          let delivered = filter ((if mode == "failure" then "Subagent failed:" else "child evidence") `Text.isInfixOf`) $
                chatMessageTextsByRole "tool" (transcriptMessagesList result.transcript)
          length delivered @?= if explicitlyConsumed then 0 else 1
        pure ()
    liftIO $ assertBool ("structured subagent completed: " <> Text.unpack mode) (isJust completed)
  remaining <- IORef.readIORef answers
  liftIO $ length remaining @?= 0

testStructuredWakeAny :: IO ()
testStructuredWakeAny = for_ ["second evidence", "Subagent failed: second failure"] \secondResult -> do
  answers <- IORef.newIORef [chatAnswer "provisional" [], chatAnswer "after second" [], chatAnswer "done" []]
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    completed <- timeout 5_000_000 $
      Agent.withRun 4 AgentTypes.ContextCompaction 1000000 agentContext [] \runtime -> do
        firstGate <- MVar.newEmptyMVar
        secondGate <- MVar.newEmptyMVar
        firstOutput <- MVar.newEmptyMVar
        secondOutput <- MVar.newEmptyMVar
        firstWorker <- Concurrency.fork "subagent" (MVar.takeMVar firstGate *> MVar.putMVar firstOutput "first evidence")
        AgentEffect.registerChild runtime.runId (AgentEffect.ChildRun "first" firstWorker firstOutput)
        secondWorker <- Concurrency.fork "subagent" (MVar.takeMVar secondGate *> MVar.putMVar secondOutput secondResult)
        AgentEffect.registerChild runtime.runId (AgentEffect.ChildRun "second" secondWorker secondOutput)
        calls <- MVar.newMVar (0 :: Int)
        let observed = runtime{AgentCore.aroundControlCall = \turn call context action -> do
              count <- MVar.modifyMVar calls (\n -> pure (n + 1, n))
              if count == 0 then MVar.putMVar secondGate () else do
                pending <- MVar.tryReadMVar firstOutput
                liftIO $ pending @?= Nothing
                MVar.putMVar firstGate ()
              runtime.aroundControlCall turn call context action}
        _ S.:> result <- S.toList (Agent.agentStream observed (startWithUser "parent"))
        count <- MVar.readMVar calls
        liftIO do
          count @?= 2
          result.finalText @?= "done"
          let outputs = chatMessageTextsByRole "tool" (transcriptMessagesList result.transcript)
          length outputs @?= 2
          assertBool "second child delivered first" (maybe False (secondResult `Text.isInfixOf`) (viaNonEmpty head outputs))
          assertBool "first child delivered only on next join" (maybe False ("first evidence" `Text.isInfixOf`) (viaNonEmpty last outputs))
    liftIO $ assertBool "join resumes without waiting for all children" (isJust completed)

testStructuredCancellation :: IO ()
testStructuredCancellation = do
  answers <- IORef.newIORef [chatAnswer "" [toolCall "block" "block" (Aeson.object [])], chatAnswer "parent provisional" []]
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    started <- MVar.newEmptyMVar
    waiting <- (MVar.newEmptyMVar :: Eff AgentStack (MVar.MVar ()))
    cleaned <- MVar.newEmptyMVar
    childCleaned <- MVar.newEmptyMVar
    never <- MVar.newEmptyMVar
    let block = AgentTool.tool "block" AgentTool.noArguments $
          (raise $ Agent.withRun 4 AgentTypes.ContextCompaction 1000000 agentContext [] \nested -> do
            output <- MVar.newEmptyMVar
            leafStarted <- MVar.newEmptyMVar
            leaf <- Concurrency.fork "grandchild" $
              (MVar.putMVar leafStarted () *> MVar.takeMVar never)
                `finally` (MVar.putMVar output "cancelled" *> MVar.putMVar cleaned ())
            AgentEffect.registerChild nested.runId (AgentEffect.ChildRun "leaf" leaf output)
            MVar.takeMVar leafStarted
            MVar.putMVar started ()
            MVar.takeMVar never
            pure (Agent.toolText "unexpected"))
            `finally` MVar.putMVar childCleaned ()
    completed <- timeout 5_000_000 do
      parent <- Async.async $
        Agent.withRun 4 AgentTypes.ContextCompaction 1000000 agentContext [] \runtime -> do
          runner <- AgentTool.startTool (SubAgentTools.subagentTool [block]) agentContext
          void $ runner runtime.toolCallMetadata (Aeson.object ["op" Aeson..= ("create" :: Text), "ttl_minutes" Aeson..= (5 :: Int), "name" Aeson..= ("worker" :: Text), "system_prompt" Aeson..= ("" :: Text), "tools" Aeson..= (["block"] :: [Text])])
          void $ runner runtime.toolCallMetadata (Aeson.object ["op" Aeson..= ("send" :: Text), "resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("child work" :: Text)])
          MVar.takeMVar started
          interpose (\env -> \case
              request@Concurrency.AwaitAny{} -> MVar.putMVar waiting () *> passthrough env request
              request -> passthrough env request) $
            S.effects (Agent.agentStream runtime (startWithUser "parent work"))
      MVar.takeMVar waiting
      Async.cancel parent
      MVar.takeMVar cleaned
      MVar.takeMVar childCleaned
      workers <- Concurrency.list
      liftIO $ assertBool "no child remains running after parent cancellation" (all Concurrency.finished (filter (\entry -> entry.label `elem` ["subagent", "grandchild"]) workers.entries))
    liftIO $ assertBool "cancellation joins child cleanup" (isJust completed)

testSubagentWaitRunIdentity :: IO ()
testSubagentWaitRunIdentity = for_ ["wait_any", "wait_all"] \operation -> do
  answers <- IORef.newIORef [chatAnswer "first result" [], chatAnswer "second result" []]
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runner <- AgentTool.startTool (SubAgentTools.subagentTool []) agentContext
    let call op fields = runner testToolCallMetadata (Aeson.object (("op" Aeson..= (op :: Text)) : fields))
        sendPrompt = call "send" ["resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("work" :: Text)]
        awaitWorkers = Concurrency.list >>= traverse_ (Concurrency.await . Concurrency.Handle . (.id)) . filter ((== "subagent") . (.label)) . (.entries)
    void $ call "create" ["ttl_minutes" Aeson..= (5 :: Int), "name" Aeson..= ("worker" :: Text)]
    void sendPrompt
    awaitWorkers
    captured <- (MVar.newEmptyMVar :: Eff AgentStack (MVar.MVar ()))
    release <- MVar.newEmptyMVar
    completed <- timeout 5_000_000 do
      waiter <- Async.async $ interpose (\env -> \case
          request@Concurrency.Await{} -> do
            result <- passthrough env request
            MVar.putMVar captured ()
            MVar.takeMVar release
            pure result
          request -> passthrough env request) $
        call operation ["resources" Aeson..= (["worker"] :: [Text])]
      MVar.takeMVar captured
      void sendPrompt
      awaitWorkers
      MVar.putMVar release ()
      result <- Async.wait waiter
      liftIO $ do
        assertBool "wait returns the original captured result" ("first result" `Text.isInfixOf` AgentTypes.toolResultContent result)
        assertBool "later run cannot replace the answer" (not ("second result" `Text.isInfixOf` AgentTypes.toolResultContent result))
    liftIO $ assertBool "captured run wait completed" (isJust completed)

testSubAgentLifecycle :: IO ()
testSubAgentLifecycle = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "block" "block" (Aeson.object [])]
    , chatAnswer "finished" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    started <- MVar.newEmptyMVar
    finish <- MVar.newEmptyMVar
    let blockTool = AgentTool.tool "block" AgentTool.noArguments do
          childMetadata <- BotTools.askToolCallMetadata
          MVar.putMVar started childMetadata
          MVar.takeMVar finish
          pure (Agent.toolText "finished")
        availableTools = [MetaTools.toolEnableTool, SandboxTools.sandboxTool, blockTool]
        tool = SubAgentTools.subagentTool availableTools
        descendantMetadata =
          testToolCallMetadata
            { Agent.agentRunId = "agent-child"
            , AgentTypes.originRunId = "agent-root"
            }
        otherContext = agentContext{Agent.message = testMessage{senderId = Just "other"}}
        otherChatContext = agentContext{Agent.message = testMessage{Message.chatId = Just "999"}}
    schema <- encodedToolParameters tool
    liftIO $ assertBool "subagent create schema should expose ttl_minutes" ("ttl_minutes" `Text.isInfixOf` schema)
    createRun <- AgentTool.startTool tool agentContext
    tooShort <- createRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("create" :: Text), "name" Aeson..= ("too-short" :: Text), "ttl_minutes" Aeson..= (4 :: Int)])
    liftIO $ assertBool "subagent rejects TTL below five minutes" ("at least 5" `Text.isInfixOf` AgentTypes.toolResultContent tooShort)
    created <- createRun descendantMetadata (Aeson.object ["op" Aeson..= ("create" :: Text), "name" Aeson..= ("researcher" :: Text), "system_prompt" Aeson..= ("Research carefully." :: Text), "tools" Aeson..= (["sandbox", "block"] :: [Text]), "ttl_minutes" Aeson..= (5 :: Int)])
    let resourceId = fromMaybe (error "missing subagent id") (Text.stripPrefix "Subagent created: " (AgentTypes.toolResultContent created))
    liftIO $ resourceId @?= "researcher"
    otherChatRun <- AgentTool.startTool tool otherChatContext
    void $ otherChatRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("create" :: Text), "name" Aeson..= ("hidden" :: Text), "system_prompt" Aeson..= ("" :: Text), "tools" Aeson..= ([] :: [Text]), "ttl_minutes" Aeson..= (5 :: Int)])
    listed <- createRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("list" :: Text)])
    liftIO $ AgentTypes.toolResultContent listed @?= "[\"researcher\"]"
    sandboxRun <- AgentTool.startTool SandboxTools.sandboxTool agentContext
    listedSandboxes <- sandboxRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("list" :: Text)])
    liftIO $ AgentTypes.toolResultContent listedSandboxes @?= "[]"
    workspaceRun <- AgentTool.startTool WorkspaceTools.workspaceTool superuserContext
    listedWorkspaces <- workspaceRun testToolCallMetadata (Aeson.object ["action" Aeson..= ("list" :: Text)])
    liftIO $ AgentTypes.toolResultContent listedWorkspaces @?= "[]"
    sendRun <- AgentTool.startTool tool otherContext
    sent <- sendRun descendantMetadata (Aeson.object ["op" Aeson..= ("send" :: Text), "resource" Aeson..= resourceId, "prompt" Aeson..= ("work" :: Text)])
    liftIO $ AgentTypes.toolResultContent sent @?= "Prompt sent."
    childMetadata <- MVar.takeMVar started
    liveTranscript <- AgentTranscript.loadRunTranscript childMetadata.agentRunId
    liftIO $ fmap (chatMessageTextsByRole "user") liveTranscript @?= Just ["work"]
    liftIO $ do
      childMetadata.originRunId @?= "agent-root"
      assertBool "child has its own run id" (childMetadata.agentRunId /= descendantMetadata.agentRunId)
      assertBool "child resources are owned by its worker" (isJust childMetadata.resourceOwner)
    steered <- sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("steer" :: Text), "resource" Aeson..= resourceId, "prompt" Aeson..= ("change direction" :: Text)])
    liftIO $ AgentTypes.toolResultContent steered @?= "Steer queued."
    void $ sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("steer" :: Text), "resource" Aeson..= resourceId, "prompt" Aeson..= ("then verify" :: Text)])
    let access = fromRight (error "missing resource access") (ResourceEffect.accessFromMessage otherContext.message)
    rootResources <- ResourceEffect.listCreatedByRuns access ["agent-root"]
    liftIO $ map (.resourceId) rootResources @?= ["researcher"]
    generatingDetail <- ResourceEffect.detail access resourceId
    liftIO $ generatingDetail @?= Right (Text.intercalate "\n"
      [ "status: generating"
      , "tools: sandbox, block"
      , "system prompt:\nResearch carefully."
      , "output:\nGenerating"
      , "life: 5m"
      ])
    MVar.putMVar finish ()
    workers <- Concurrency.list
    let worker = fromMaybe (error "missing subagent worker") (find ((== "subagent") . (.label)) workers.entries)
    Concurrency.await Concurrency.Handle{handleId = worker.id}
    renamed <- sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("rename" :: Text), "resource" Aeson..= resourceId, "name" Aeson..= ("reviewer" :: Text)])
    liftIO $ AgentTypes.toolResultContent renamed @?= "Subagent renamed: reviewer"
    queried <- sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("query" :: Text), "resource" Aeson..= ("reviewer" :: Text)])
    liftIO $ AgentTypes.toolResultContent queried @?= "finished"
    requests <- liftIO (IORef.readIORef captured)
    liftIO $ case requests of
      [_initial, afterTool] ->
        chatMessageTextsByRole "user" afterTool @?= ["work", "change direction", "then verify"]
      other ->
        assertFailure [i|expected two subagent model requests, got #{length other}|]
    rejectedSteer <- sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("steer" :: Text), "resource" Aeson..= ("reviewer" :: Text), "prompt" Aeson..= ("too late" :: Text)])
    liftIO $ AgentTypes.toolResultContent rejectedSteer @?= "Subagent is not generating."
    finishedDetail <- ResourceEffect.detail access "reviewer"
    liftIO $ assertBool "subagent detail reports final output" (either (const False) ("output:\nfinished" `Text.isInfixOf`) finishedDetail)
    destroyed <- sendRun testToolCallMetadata (Aeson.object ["op" Aeson..= ("delete" :: Text), "resource" Aeson..= ("reviewer" :: Text)])
    liftIO $ AgentTypes.toolResultContent destroyed @?= "Subagent destroyed."
    savedTranscript <- AgentTranscript.loadRunTranscript childMetadata.agentRunId
    liftIO $ do
      fmap (chatMessageTextsByRole "user") savedTranscript @?= Just ["work", "change direction", "then verify"]
      assertBool "completed answer survives resource destruction" $
        maybe False (elem "finished" . chatMessageTextsByRole "assistant") savedTranscript


testSubAgentWaitOperations :: IO ()
testSubAgentWaitOperations = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "block-1" "block" (Aeson.object [])]
    , chatAnswer "" [toolCall "block-2" "block" (Aeson.object [])]
    , chatAnswer "finished" []
    , chatAnswer "finished" []
    ]
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    firstGate <- MVar.newEmptyMVar
    secondGate <- MVar.newEmptyMVar
    firstStarted <- MVar.newEmptyMVar
    secondStarted <- MVar.newEmptyMVar
    let blockTool = AgentTool.tool "block" AgentTool.noArguments do
          context <- BotTools.askToolContext
          let (started, gate)
                | context.systemContext == "first" = (firstStarted, firstGate)
                | otherwise = (secondStarted, secondGate)
          MVar.putMVar started ()
          MVar.takeMVar gate
          pure (Agent.toolText "finished")
        tool = SubAgentTools.subagentTool [blockTool]
    run <- AgentTool.startTool tool agentContext
    let create name =
          run testToolCallMetadata $
            Aeson.object
              [ "op" Aeson..= ("create" :: Text)
              , "name" Aeson..= (name :: Text)
              , "system_prompt" Aeson..= (name :: Text)
              , "tools" Aeson..= (["block"] :: [Text])
              , "ttl_minutes" Aeson..= (5 :: Int)
              ]
        sendPrompt resourceId =
          run testToolCallMetadata $
            Aeson.object
              [ "op" Aeson..= ("send" :: Text)
              , "resource" Aeson..= (resourceId :: Text)
              , "prompt" Aeson..= ("work" :: Text)
              ]
        wait operation =
          run testToolCallMetadata $
            Aeson.object
              [ "op" Aeson..= (operation :: Text)
              , "resources" Aeson..= (["first", "second"] :: [Text])
              ]
        decodeResult result =
          fromRight (error "invalid subagent wait JSON") $
            Aeson.eitherDecodeStrict (TextEncoding.encodeUtf8 (AgentTypes.toolResultContent result))

    void (create "first")
    void (create "second")
    void (sendPrompt "first")
    void (sendPrompt "second")
    MVar.takeMVar firstStarted
    MVar.takeMVar secondStarted

    (waitedAny, ()) <- Async.concurrently
      (wait "wait_any")
      (MVar.putMVar secondGate ())
    liftIO $ decodeResult waitedAny @?=
      Aeson.object
        [ "resource" Aeson..= ("second" :: Text)
        , "output" Aeson..= ("finished" :: Text)
        ]

    firstStillRunning <- run testToolCallMetadata $
      Aeson.object
        [ "op" Aeson..= ("query" :: Text)
        , "resource" Aeson..= ("first" :: Text)
        ]
    liftIO $ AgentTypes.toolResultContent firstStillRunning @?= "The subagent is still generating."

    (waitedAll, ()) <- Async.concurrently
      (wait "wait_all")
      (MVar.putMVar firstGate ())
    liftIO $ decodeResult waitedAll @?=
      Aeson.toJSON
        [ Aeson.object
            [ "resource" Aeson..= ("first" :: Text)
            , "output" Aeson..= ("finished" :: Text)
            ]
        , Aeson.object
            [ "resource" Aeson..= ("second" :: Text)
            , "output" Aeson..= ("finished" :: Text)
            ]
        ]

testSendReplyToolUsesChatEffect :: IO ()
testSendReplyToolUsesChatEffect = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "send_reply" (Aeson.object ["text" Aeson..= ("hello" :: Text), "image_urls" Aeson..= ["media:test-image" :: Text]])]
    , chatAnswer "sent" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, _) <- runAgentWith answers (ChatMock (Just replies) (Just "42") Nothing) do
    runAgentWithToolMessageCapture 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "send it") recorded remembered
  answer @?= "sent"
  IORef.readIORef replies >>= (@?= ["hello\n[image] media:test-image"])
  IORef.readIORef recorded >>= (@?= ["hello\n[image] media:test-image"])
  IORef.readIORef remembered >>= (@?= [Just "42"])

  forM_ [ChatTools.sendReplyTool, ChatTools.sendMessageTool] $ \chatTool -> do
    forM_ [True, False] $ \cacheSucceeds -> do
      sent <- IORef.newIORef ([] :: [Text])
      result <- runEff $ runConcurrent $
        (if cacheSucceeds then runMediaNormalizingRefs else runMediaLeavingRefs) $
        Chat.runChatWith defaultAgentMockChatDriver
          { agentReply = \_ body -> do
              liftIO $ IORef.modifyIORef' sent (<> [body])
              pure (Right "42")
          } do
            run <- AgentTool.startTool chatTool agentContext
            run testToolCallMetadata (Aeson.object
              [ "text" Aeson..= ("hello" :: Text)
              , "image_urls" Aeson..= ["https://example.test/image.png" :: Text]
              ])
      IORef.readIORef sent >>= (@?= if cacheSucceeds
        then ["hello\n[image] media:https://example.test/image.png"]
        else [])
      unless cacheSucceeds $
        assertBool "cache failure is reported" ("could not be cached" `Text.isInfixOf` AgentTypes.toolResultContent result)

testSendMessageToolOmitsReplyTarget :: IO ()
testSendMessageToolOmitsReplyTarget = do
  sent <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  result <- runEff $
    runConcurrent $
      Media.runMediaPassthrough $
      Chat.runChatWith defaultAgentMockChatDriver
        { agentReply = \message body -> do
            liftIO $ IORef.modifyIORef' sent (<> [(message.messageId, body)])
            pure (Right "43")
        } $
        Chat.runChatRecordingExtraMessages
          (\messageId -> liftIO $ IORef.modifyIORef' remembered (<> [messageId])) do
          run <- AgentTool.startTool ChatTools.sendMessageTool agentContext
          run testToolCallMetadata (Aeson.object ["text" Aeson..= ("hello" :: Text)])
  AgentTypes.toolResultContent result @?= "Sent message ids: [MessageId \"43\"]"
  IORef.readIORef sent >>= (@?= [(Nothing, "hello")])
  IORef.readIORef remembered >>= (@?= [Just "43"])

testToolReplyMiddlewareNormalizesReplyImages :: IO ()
testToolReplyMiddlewareNormalizesReplyImages = do
  replies <- IORef.newIORef ([] :: [Text])
  runEff $
    runConcurrent $
    runMediaNormalizingRefs $
      Chat.runChatWith defaultAgentMockChatDriver { agentReply = \_ body -> do
          liftIO $ IORef.modifyIORef' replies (<> [body])
          pure (Right "42")
        } do
          runtime <- startTestRuntime maxBound agentContext []
          let program = Agent.withNormalizingToolReplies runtime
          _ <- program.aroundToolCall 1 (toolCall "call-1" "send_reply" (Aeson.object [])) HList.HNil do
            void $ Chat.replyTo testMessage (ReplyBody.imageDirective "https://example.test/image.png")
            pure (Agent.toolText "done")
          pure ()
  (map Text.strip <$> IORef.readIORef replies) >>= (@?= ["[image] media:https://example.test/image.png"])

testToolReplyMiddlewareRejectsUncachedRemoteImages :: IO ()
testToolReplyMiddlewareRejectsUncachedRemoteImages = do
  replies <- IORef.newIORef ([] :: [Text])
  result <- runEff $
    runConcurrent $
    runMediaLeavingRefs $
      Chat.runChatWith defaultAgentMockChatDriver { agentReply = \_ body -> do
          liftIO $ IORef.modifyIORef' replies (<> [body])
          pure (Right "42")
        } do
          runtime <- startTestRuntime maxBound agentContext []
          let program = Agent.withNormalizingToolReplies runtime
          program.aroundToolCall 1 (toolCall "call-1" "send_reply" (Aeson.object [])) HList.HNil do
            sent <- Chat.replyTo testMessage (ReplyBody.imageDirective "https://example.test/image.png")
            pure (Agent.toolText if null (rights sent) then Text.intercalate "\n" (lefts sent) else "sent")
  AgentTypes.toolResultContent result @?= "Image reply contains remote image URLs that could not be cached: https://example.test/image.png"
  IORef.readIORef replies >>= (@?= [])

testSendFileToolUploadsViaChatEffect :: IO ()
testSendFileToolUploadsViaChatEffect = do
  uploads <- IORef.newIORef ([] :: [(FilePath, Maybe Text)])
  replies <- IORef.newIORef ([] :: [Text])
  result <- runSendFileTool replies \_ path fileName -> do
    liftIO $ IORef.modifyIORef' uploads (<> [(path, fileName)])
    pure (Right "900")
  case result of
    Agent.ToolSucceeded{content} ->
      assertBool "tool result should describe sent file" ("Sent file /tmp/report.txt" `Text.isInfixOf` content)
    Agent.ToolFailed{failure} ->
      assertFailure [i|expected file upload success, got #{show failure :: String}|]
  IORef.readIORef uploads >>= (@?= [("/tmp/report.txt", Nothing)])
  IORef.readIORef replies >>= (@?= [])

testSendFileToolReportsUploadFailure :: IO ()
testSendFileToolReportsUploadFailure = do
  replies <- IORef.newIORef ([] :: [Text])
  result <- runSendFileTool replies \_ _ _ ->
    pure (Left "upload failed")
  case result of
    Agent.ToolFailed{failure} -> do
      failure.userMessage @?= "发送文件失败：upload failed"
      failure.category @?= Agent.ExternalServiceUnavailable
    Agent.ToolSucceeded{} ->
      assertFailure "expected file upload failure"
  IORef.readIORef replies >>= (@?= ["发送文件失败：upload failed"])

testSendFileToolIsNoisyAndSuperuserOnly :: IO ()
testSendFileToolIsNoisyAndSuperuserOnly = do
  let tool = ChatTools.sendFileTool :: BotTool (Eff '[Chat.Chat, IOE])
      qqContext =
        superuserContext
          { Agent.message = superuserContext.message{Message.platform = PlatformQQ}
          }
  AgentTool.toolIsNoisy tool @?= True
  AgentTool.toolAllowed tool agentContext @?= False
  AgentTool.toolAllowed tool superuserContext @?= True
  (telegramDescription, qqDescription) <-
    runEff
    . Chat.runChatWith defaultAgentMockChatDriver
    $ do
      telegramSchema <- AgentTool.resolveToolSchema tool superuserContext (startWithUser "") 0
      qqSchema <- AgentTool.resolveToolSchema tool qqContext (startWithUser "") 0
      pure (foldMap (.description) telegramSchema, foldMap (.description) qqSchema)
  assertBool "Telegram description should not mention NapCat" (not ("NapCat" `Text.isInfixOf` telegramDescription))
  assertBool "QQ description should mention NapCat" ("NapCat" `Text.isInfixOf` qqDescription)

testUploadFileName :: IO ()
testUploadFileName = do
  Driver.uploadFileName "/tmp/cache.bin" Nothing @?= "cache.bin"
  Driver.uploadFileName "/tmp/cache.bin" (Just "../report.txt") @?= "report.txt"
  Driver.uploadFileName "/tmp/cache.bin" (Just " ") @?= "cache.bin"

testSendMediaToolUploadsCachedMedia :: IO ()
testSendMediaToolUploadsCachedMedia =
  withSQLiteTempPath "send-media" \dbPath ->
    withTempDir "send-media-cache" \dir -> do
      uploads <- IORef.newIORef ([] :: [(FilePath, Maybe Text)])
      recorded <- IORef.newIORef ([] :: [(Maybe MessageId, Text, [MessageFile])])
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          driver = defaultAgentMockChatDriver
            { agentUploadFile = \_ path fileName -> do
                liftIO $ IORef.modifyIORef' uploads (<> [(path, fileName)])
                pure (Right "902")
            }
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
              . Chat.runChatWith driver
      runResult <- runEff $ runStack do
        mediaRef <- fromMaybe (error "expected media ref") <$> Media.storeMediaObject Media.MediaObject
          { bytes = Q.fromStrict "generated file"
          , mimeType = "image/png"
          , sourceName = Just "generated.png"
          }
        expectedPath <- fromMaybe (error "expected local media path") <$> Media.localMediaPath mediaRef
        (defaultResult, namedResult) <- Chat.runChatRecordingSelfMessages
          (\messageId body files -> liftIO $ IORef.modifyIORef' recorded (<> [(messageId, body, files)])) do
            runner <- AgentTool.startTool MediaTools.sendMediaTool agentContext
            (,) <$> runner testToolCallMetadata (Aeson.object ["media_id" Aeson..= mediaRef])
                <*> runner testToolCallMetadata (Aeson.object
                  [ "media_id" Aeson..= mediaRef
                  , "filename" Aeson..= ("../report.png" :: Text)
                  ])
        pure (expectedPath, defaultResult, namedResult)
      (expectedPath, defaultResult, namedResult) <- either assertFailure pure runResult
      let tool = MediaTools.sendMediaTool :: BotTool (Eff AgentStack)
      AgentTool.toolIsNoisy tool @?= True
      assertBool "send_media should be available to normal users" (AgentTool.toolAllowed tool agentContext)
      IORef.readIORef uploads >>= (@?= [(expectedPath, Nothing), (expectedPath, Just "../report.png")])
      recordedMessages <- IORef.readIORef recorded
      map (\(messageId, _, _) -> messageId) recordedMessages @?= [Just "902", Just "902"]
      assertBool "image uploads should retain a preview ref in chat logs"
        (all ("[image] media:mf_" `Text.isPrefixOf`) [body | (_, body, _) <- recordedMessages])
      assertBool "uploads should retain downloadable file metadata in chat logs"
        (all (not . null) [files | (_, _, files) <- recordedMessages])
      traverse_ assertSendMediaSucceeded [defaultResult, namedResult]
  where
    assertSendMediaSucceeded = \case
      Agent.ToolSucceeded{content} ->
        assertBool "tool result should report sent media" ("Sent media media:mf_" `Text.isInfixOf` content)
      Agent.ToolFailed{failure} ->
        assertFailure [i|send_media failed: #{show failure :: String}|]

testSuccessfulMediaSendsRecordEveryPlatform :: IO ()
testSuccessfulMediaSendsRecordEveryPlatform =
  withSQLiteTempPath "outgoing-media-platforms" \dbPath ->
    withTempDir "outgoing-media-platforms-cache" \dir -> do
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          driver = defaultAgentMockChatDriver{agentReply = \_ _ -> pure (Right "sent")}
          platforms = [PlatformQQ, PlatformTelegram, PlatformMatrix, PlatformDiscord, PlatformRPC, PlatformACP]
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
              . Chat.runChatWith driver
      result <- runEff $ runStack $ ChatDriver.withRecordingOutgoingMediaPlatforms do
        mediaRef <- fromMaybe (error "expected media ref") <$> Media.storeMediaObject Media.MediaObject
          { bytes = Q.fromStrict "generated image"
          , mimeType = "image/png"
          , sourceName = Just "llm-image.png"
        }
        for_ platforms \platform ->
          void $ Chat.sendReplyMessage (agentContext.message{Message.platform = platform}) (ReplyBody.imageDirective mediaRef)
        Media.mediaFileInfoByRef mediaRef >>= traverse (Media.mediaCacheEntry . (.fileId))
      entry <- either assertFailure (maybe (assertFailure "expected media entry") pure . join) result
      sort entry.platforms @?= sort (map chatPlatformKey platforms)

runSendFileTool
  :: IORef.IORef [Text]
  -> (IncomingMessage -> FilePath -> Maybe Text -> Eff '[IOE] (Either Text MessageId))
  -> IO Agent.ToolResult
runSendFileTool replies upload =
  runEff $
    Chat.runChatWith
      defaultAgentMockChatDriver
        { agentReply = \_ body -> do
            liftIO $ IORef.modifyIORef' replies (<> [body])
            pure (Right "901")
        , agentUploadFile = upload
        } do
        runner <- AgentTool.startTool ChatTools.sendFileTool superuserContext
        runner testToolCallMetadata (Aeson.object ["path" Aeson..= ("file:///tmp/report.txt" :: Text)])

testCurrentSenderChatLogToolQueriesChatLog :: IO ()
testCurrentSenderChatLogToolQueriesChatLog = for_ ["global", "dm"] \scope -> do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "sender_log" (Aeson.object ["scope" Aeson..= (scope :: Text), "keywords" Aeson..= ([["needle"] :: [Text]] :: [[Text]]), "limit" Aeson..= (10 :: Int), "before" Aeson..= ("2100-01-01T00:00:00Z" :: Text)])]
    , chatAnswer "found" []
    ]
  (answer, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    ChatLog.recordMessage (chatLogMessage 301 "200" 100 "older needle")
    ChatLog.recordMessage (chatLogMessage 302 "201" 100 "other sender needle")
    ChatLog.recordMessage (chatLogMessage 303 "200" 101 "other chat needle")
    ChatLog.recordMessage (chatLogMessage 304 "200" 100 "newer needle")
    ChatLog.recordMessage (chatLogMessage 305 "200" 100 "group needle"){kind = ChatGroup}
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "search my history")
  answer @?= "found"
  entries <- decodeSingleChatLogToolOutput transcript
  texts <- traverse (either assertFailure pure . AesonTypes.parseEither (Aeson.withObject "chat log entry" (\entry -> entry Aeson..: "text" :: AesonTypes.Parser Text))) entries
  texts @?= (["group needle" | scope == "global"] <> ["newer needle", "other chat needle", "older needle"])
  for_ entries \case
    Aeson.Object entry ->
      sort (AesonKeyMap.keys entry) @?= sort (map AesonKey.fromText ["timestamp", "chatId", "senderId", "senderUsername", "messageId", "imageUrls", "text"])
    _ -> assertFailure "expected chat log entry object"

testChatLogToolFiltersBySender :: IO ()
testChatLogToolFiltersBySender = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "chat_log" (Aeson.object ["sender" Aeson..= ("201" :: Text), "limit" Aeson..= (10 :: Int)])]
    , chatAnswer "found" []
    ]
  (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    ChatLog.recordMessage (chatLogMessage 301 "200" 100 "alice")
    ChatLog.recordMessage (chatLogMessage 302 "201" 100 "bob")
    ChatLog.recordMessage (chatLogMessage 303 "201" 101 "bob elsewhere")
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "search this chat")
  entries <- decodeSingleChatLogToolOutput transcript
  texts <- traverse (either assertFailure pure . AesonTypes.parseEither (Aeson.withObject "chat log entry" (\entry -> entry Aeson..: "text" :: AesonTypes.Parser Text))) entries
  texts @?= ["bob"]

testChatLogToolIgnoresBlankSender :: IO ()
testChatLogToolIgnoresBlankSender = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "chat_log" (Aeson.object
        [ "before" Aeson..= ("2100-01-01T00:00:00Z" :: Text)
        , "include_bot_messages" Aeson..= True
        , "limit" Aeson..= (100 :: Int)
        , "sender" Aeson..= ("" :: Text)
        , "since" Aeson..= ("1970-01-01T00:00:00Z" :: Text)
        ])]
    , chatAnswer "found" []
    ]
  (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    ChatLog.recordMessage (chatLogMessage 301 "200" 100 "alice")
    ChatLog.recordMessage (chatLogMessage 302 "201" 100 "bob")
    ChatLog.recordMessage (chatLogMessage 303 "201" 101 "bob elsewhere")
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "show recent messages")
  entries <- decodeSingleChatLogToolOutput transcript
  texts <- traverse (either assertFailure pure . AesonTypes.parseEither (Aeson.withObject "chat log entry" (\entry -> entry Aeson..: "text" :: AesonTypes.Parser Text))) entries
  texts @?= ["alice", "bob"]

testAddReactionTool :: IO ()
testAddReactionTool = do
  for_ [(PlatformQQ, "QQ emoji ID", "Telegram"), (PlatformTelegram, "ReactionType", "Discord"), (PlatformDiscord, "name:id", "Matrix"), (PlatformMatrix, "native event ID", "QQ")] \(platform, expected, absent) -> do
    description <- runEff . Chat.runChatWith defaultAgentMockChatDriver $ do
      schema <- AgentTool.resolveToolSchema ChatTools.addReactionTool
        agentContext{Agent.message = testMessage{Message.platform = platform}} (startWithUser "") 0
      pure (foldMap (.description) schema)
    assertBool "reaction description should explain the current platform" (expected `Text.isInfixOf` description)
    assertBool "reaction description should omit other platforms" (not (absent `Text.isInfixOf` description))
  let native = Aeson.object ["type" Aeson..= ("custom_emoji" :: Text), "custom_emoji_id" Aeson..= ("123456" :: Text)]
  for_ [(Nothing, Aeson.String "任意 reaction"), (Just "$event:server", native)] \(target, reaction) -> do
    answers <- IORef.newIORef
      [ chatAnswer "" [toolCall "call-1" "add_reaction" (Aeson.object
          (["reaction" Aeson..= reaction] <> maybe [] (\value -> ["message_id" Aeson..= (value :: Text)]) target))]
      , chatAnswer "done" []
      ]
    calls <- IORef.newIORef []
    (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) $
      interpose (\localEnv -> \case
        Chat.AddReaction message messageId value -> do
          liftIO $ IORef.modifyIORef' calls (<> [(message.chatId, messageId, value)])
          pure (Right ())
        operation -> passthrough localEnv operation) $
        runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "react")
    IORef.readIORef calls >>= (@?= [(testMessage.chatId, fromMaybe "missing" ((textMessageId <$> target) <|> testMessage.messageId), reaction)])
    assertTimedToolOutputs transcript ["Reaction added."]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "add_reaction" (Aeson.object ["reaction" Aeson..= ("👍" :: Text)])]
    , chatAnswer "failed" []
    ]
  (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) $
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "react")
  assertBool "unsupported driver must report failure" (any (Text.isInfixOf "does not support reactions") (toolOutputs transcript))

testUserAvatarToolQueriesChatEffect :: IO ()
testUserAvatarToolQueriesChatEffect = do
  let avatar = Aeson.object
        [ "platform" Aeson..= ("telegram" :: Text)
        , "user_id" Aeson..= (200 :: Integer)
        , "avatar_url" Aeson..= ("https://example.test/avatar.jpg" :: Text)
        ]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "user_avatar" (Aeson.object ["user_id" Aeson..= ("200" :: Text)])]
    , chatAnswer "found" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, transcript) <- runAgentWith answers (ChatMock (Just replies) (Just "44") (Just avatar)) do
    runAgentWithToolMessageCapture 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "avatar?") recorded remembered
  answer @?= "found"
  assertTimedToolOutputs transcript [jsonText avatar]
  imageContextUrls transcript @?= ["https://example.test/avatar.jpg"]
  -- The avatar tool should emit the avatar as a chat image, not only return JSON to the model.
  IORef.readIORef replies >>= (@?= ["[image] https://example.test/avatar.jpg"])
  IORef.readIORef recorded >>= (@?= ["[image] https://example.test/avatar.jpg"])
  IORef.readIORef remembered >>= (@?= [Just "44"])

testUserAvatarToolRequiresUserId :: IO ()
testUserAvatarToolRequiresUserId = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "user_avatar" (Aeson.object [])]
    , chatAnswer "rejected" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  (answer, transcript) <- runAgentWith answers (ChatMock (Just replies) (Just "44") Nothing) do
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "avatar?")
  answer @?= "rejected"
  assertTimedToolOutputs transcript ["Error in $: key \"user_id\" not found"]
  IORef.readIORef replies >>= (@?= [])

testUserAvatarToolRejectsZeroUserId :: IO ()
testUserAvatarToolRejectsZeroUserId = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "user_avatar" (Aeson.object ["user_id" Aeson..= (0 :: Integer)])]
    , chatAnswer "rejected" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  (answer, transcript) <- runAgentWith answers (ChatMock (Just replies) (Just "44") Nothing) do
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["chat"] "avatar?")
  answer @?= "rejected"
  assertTimedToolOutputs transcript ["Error in $: user_id must not be 0."]
  IORef.readIORef replies >>= (@?= [])

testTypstToImageToolRendersAndSendsImage :: IO ()
testTypstToImageToolRendersAndSendsImage = do
  let source = "#set page(width: auto, height: auto)\nHello from Typst"
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "typst_render" (Aeson.object ["source" Aeson..= source, "format" Aeson..= ("png" :: Text), "caption" Aeson..= ("demo" :: Text)])]
    , chatAnswer "sent" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  rendered <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, _) <- runAgentWithTypst rendered answers (ChatMock (Just replies) (Just "43") Nothing) do
    runAgentWithToolMessageCapture 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "render typst") recorded remembered
  answer @?= "sent"
  IORef.readIORef rendered >>= (@?= [source])
  IORef.readIORef replies >>= (@?= ["[image] file:///tmp/cosmobot-agent-spec-typst.png"])
  IORef.readIORef recorded >>= (@?= ["[image] file:///tmp/cosmobot-agent-spec-typst.png"])
  IORef.readIORef remembered >>= (@?= [Just "43"])

testEditImageToolEditsCurrentMessageImageAndSendsResult :: IO ()
testEditImageToolEditsCurrentMessageImageAndSendsResult = do
  let inputImage = "https://example.test/input.png"
      maskImage = "https://example.test/mask.png"
      editedMediaRef = "media:mf_edited"
      editedImage = "[image] " <> editedMediaRef
      message = testMessageWithImages [inputImage]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "image_edit" (Aeson.object ["prompt" Aeson..= ("make it brighter" :: Text), "mask_image_url" Aeson..= maskImage])]
    , chatAnswer "done" []
    ]
  editCalls <- IORef.newIORef ([] :: [ImageEditCall])
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, transcript) <- runAgentWithImageEdit answers editCalls editedImage (ChatMock (Just replies) (Just "47") Nothing) do
    runAgentWithToolMessageCapture 4 (agentContext{Agent.message = message, Agent.input = inputWithImages message.text message.imageUrls}) AgentTools.defaultTools (startWithEnabledTools ["work"] "edit this") recorded remembered
  answer @?= "done"
  IORef.readIORef editCalls >>= (@?= [ImageEditCall "make it brighter" [inputImage] (Just maskImage) LLM.defaultImageRequestOptions])
  IORef.readIORef replies >>= assertElem editedImage
  IORef.readIORef recorded >>= assertElem editedImage
  assertBool "tool result should include edited media id" (editedMediaRef `Text.isInfixOf` Text.unlines (toolOutputs transcript))
  imageContextUrls transcript @?= [editedMediaRef]

testAskHandlerPassesReferencedImagesToEditImageTool :: IO ()
testAskHandlerPassesReferencedImagesToEditImageTool = do
  let referencedImage = "https://example.test/replied.png"
      editedImage = "[image] data:image/png;base64,edited"
      prompt = "make the replied image brighter"
      referenced = ReferencedMessage
        { messageId = Just "70001"
        , senderDisplayName = Just "Bob"
        , senderIdentifier = Just "10001"
        , senderIsBot = False
        , text = ""
        , imageUrls = [referencedImage]
        , files = []
        }
      message = askHandlerMessage
        { replyToMessageId = Just "70001"
        , imageUrls = []
        , text = "krkr 把回复里的图调亮"
        }
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-enable" "tool_enable" (Aeson.object ["tags" Aeson..= ["work" :: Text]])]
    , chatAnswer "" [toolCall "call-1" "image_edit" (Aeson.object ["prompt" Aeson..= prompt])]
    , chatAnswer "done" []
    ]
  editCalls <- IORef.newIORef ([] :: [ImageEditCall])
  replies <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithImageEditAndReferencedMessage answers editCalls editedImage (Just referenced) (ChatMock (Just replies) (Just "47") Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads message
  IORef.readIORef editCalls >>= (@?= [ImageEditCall prompt [referencedImage] Nothing LLM.defaultImageRequestOptions])

testAskHandlerIncludesReferencedImageUrlsInTextContext :: IO ()
testAskHandlerIncludesReferencedImageUrlsInTextContext = do
  let referencedImage = "media:mf_replied"
      referenced = ReferencedMessage
        { messageId = Just "70001"
        , senderDisplayName = Just "Bob"
        , senderIdentifier = Just "10001"
        , senderIsBot = False
        , text = "original image"
        , imageUrls = [referencedImage]
        , files = []
        }
      message = askHandlerMessage
        { replyToMessageId = Just "70001"
        , replyQuote = Just "original"
        , imageUrls = []
        , text = "krkr 重发被回复的图"
        }
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  rendered <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    (Just captured)
    answers
    (ChatMock Nothing Nothing Nothing)
    (Just referenced)
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer") do
      threads <- newThreadStore
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads message
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just request -> do
      let userText = Text.unlines (chatMessageTextsByRole "user" request)
      assertBool "referenced image URL should appear in text context" ("被回复图片：media:mf_replied" `Text.isInfixOf` userText)
      assertBool "full replied text is retained" ("original image" `Text.isInfixOf` userText)
      assertBool "selected quote is separate" ("User-selected quote:\n> original" `Text.isInfixOf` userText)
      requestUserImageUrls request @?= [referencedImage]
    Nothing ->
      assertFailure "expected captured LLM request"

testAskHandlerIncludesFilesInTextContext :: IO ()
testAskHandlerIncludesFilesInTextContext = do
  let referencedFile = MessageFile{name = "old.txt", ref = "media:mf_old"}
      currentFile = MessageFile{name = "new.txt", ref = "media:mf_new"}
      referenced = ReferencedMessage
        { messageId = Just "70001"
        , senderDisplayName = Just "Bob"
        , senderIdentifier = Just "10001"
        , senderIsBot = False
        , text = ""
        , imageUrls = []
        , files = [referencedFile]
        }
      message = askHandlerMessage
        { replyToMessageId = Just "70001"
        , files = [currentFile]
        , text = "krkr compare files"
        }
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  rendered <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    (Just captured)
    answers
    (ChatMock Nothing Nothing Nothing)
    (Just referenced)
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer") do
      threads <- newThreadStore
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads message
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just request -> do
      let userText = Text.unlines (chatMessageTextsByRole "user" request)
      assertBool ("referenced file should appear in text context: " <> Text.unpack userText) ("被回复文件：old.txt (media:mf_old)" `Text.isInfixOf` userText)
      assertBool ("current file should appear in text context: " <> Text.unpack userText) ("附件：new.txt (media:mf_new)" `Text.isInfixOf` userText)
    Nothing ->
      assertFailure "expected captured LLM request"

testAskHandlerIncludesReferencedFailure :: IO ()
testAskHandlerIncludesReferencedFailure =
  for_ ["!ask inspect this", "!draw inspect this", "@bot inspect this"] $ \prompt -> do
    answers <- IORef.newIORef [chatAnswer "done" []]
    captured <- IORef.newIORef []
    let message = askHandlerMessage
          { replyToMessageId = Just "70001"
          , text = prompt
          , digest = askHandlerMessage.digest{mentionsBot = True}
          , files = [MessageFile "current.txt" "media:mf_current"]
          }
    runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) $
      interpose (\env -> \case
        Chat.GetMessageContent _ _ -> throwIO (TelegramProtocol.TelegramAPIError 400 "Bad Request: file is too big" Nothing)
        op -> passthrough env op) do
          threads <- newThreadStore
          runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads message
    requests <- IORef.readIORef captured
    case viaNonEmpty head requests of
      Nothing -> assertFailure "expected an LLM request despite the failed lookup"
      Just request -> do
        let userText = Text.unlines (chatMessageTextsByRole "user" request)
        assertBool "original failure is included in context" $
          "Could not read the replied message: Bad Request: file is too big" `Text.isInfixOf` userText
        Text.count "Could not read the replied message" userText @?= 1
        assertBool "current prompt is retained" ("inspect this" `Text.isInfixOf` userText)
        assertBool "current attachments are retained" ("current.txt (media:mf_current)" `Text.isInfixOf` userText)

testAskHandlerHandlesReplyToNonBotMessageByChatKind :: IO ()
testAskHandlerHandlesReplyToNonBotMessageByChatKind = do
  answers <- IORef.newIORef [chatAnswer "mentioned" [], chatAnswer "private" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  rendered <- IORef.newIORef ([] :: [Text])
  let referenced = ReferencedMessage
        { messageId = Just "70001"
        , senderDisplayName = Just "Bob"
        , senderIdentifier = Just "10001"
        , senderIsBot = False
        , text = "not a bot message"
        , imageUrls = []
        , files = []
        }
      message = askHandlerMessage
        { replyToMessageId = Just "70001"
        , text = "follow up"
        }
      mentioned =
        message
          { messageId = Just "70002"
          , digest = message.digest{mentionsBot = True}
          , text = "@bot follow up"
          }
      privateReply =
        message
          { messageId = Just "70003"
          , kind = ChatPrivate
          , chatId = Nothing
          }
  _ <- runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    (Just captured)
    answers
    (ChatMock Nothing Nothing Nothing)
    (Just referenced)
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer") do
      threads <- newThreadStore
      before <- map (.id) . (.entries) <$> Concurrency.list
      runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) message
      afterSnapshot <- map (.id) . (.entries) <$> Concurrency.list
      liftIO $ afterSnapshot @?= before
      liftIO $ IORef.readIORef captured >>= assertBool "unmentioned reply should not call the LLM" . null
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads mentioned
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads privateReply
  IORef.readIORef captured >>= assertEqual "mentioned group and unmentioned private replies should call the LLM" 2 . length

testAskHandlerGroupIdentity :: Assertion
testAskHandlerGroupIdentity =
  for_ [(ChatGroup, Just "Alice", Just "Global", Just "42", "!ask hello", "Alice (@42): ")
       ,(ChatGroup, Just " ", Just "Global", Just "42", "!ask hello", "Global (@42): ")
       ,(ChatGroup, Nothing, Nothing, Just "42", "!ask hello", "42 (@42): ")
       ,(ChatGroup, Just "Alice", Nothing, Just "@alice:example.org", "!ask hello", "Alice (@alice:example.org): ")
       ,(ChatGroup, Just "Alice", Nothing, Just "42", "hello", "Alice (@42): ")
       ,(ChatPrivate, Just "Alice", Nothing, Just "42", "!ask hello", "")
       ,(ChatGroup, Just "Alice", Nothing, Nothing, "!ask hello", "Alice: ")
       ,(ChatGroup, Nothing, Nothing, Nothing, "!ask hello", "unknown: ")
       ] \(kind, displayName, globalName, sender, prompt, prefix) -> do
    let message = askHandlerMessage
          { kind, senderId = sender, senderDisplayName = displayName
          , senderGlobalDisplayName = globalName, text = prompt
          , digest = askHandlerMessage.digest{mentionsBot = True}
          }
        followUp = message{messageId = Just "70002", replyToMessageId = Just "900", replyQuote = Just "first", text = "again"}
    answers <- IORef.newIORef [chatAnswer "first" [], chatAnswer "second" []]
    captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
    _ <- runAgentCapturingMessages captured answers (ChatMock Nothing (Just "900") Nothing) do
      threads <- newThreadStore
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads message
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads followUp
    requests <- IORef.readIORef captured
    map (chatMessageTextsByRole "user") requests @?=
      [[prefix <> "hello"], [prefix <> "hello", prefix <> "again\n\nUser-selected quote:\n> first\n"]]

testAskHandlerRoutesActiveReplyAsSteering :: IO ()
testAskHandlerRoutesActiveReplyAsSteering = for_ [ChatPrivate, ChatGroup] \kind -> do
  let message = testMessage
        { kind
        , senderDisplayName = Just "Alice"
        , digest = emptyMessageDigest{chatIsAllowed = kind == ChatGroup, senderIsAllowed = kind == ChatPrivate}
        }
  answers <- IORef.newIORef [chatAnswer "continued by another user" []]
  queued <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    threads <- newThreadStore
    active <- fromMaybe (error "expected active thread") <$>
      rememberActiveThread threads "test-run" Nothing (Just (messageKey 1)) message "start" (Concurrency.Handle (Concurrency.Id 1)) (startWithUser "start")
    let steer :: IncomingMessage
        steer =
          message
            { messageId = Just (integerMessageId 2)
            , replyToMessageId = Just (integerMessageId 1)
            , text = "change direction"
            }
        otherSender =
          steer
            { messageId = Just (integerMessageId 3)
            , senderId = Just "201"
            , text = "hijack"
            }
        askCommand =
          message
            { messageId = Just (integerMessageId 4)
            , replyToMessageId = Just (integerMessageId 1)
            , text = "!ask start over"
            }
        imageSteer =
          message
            { messageId = Just (integerMessageId 5)
            , replyToMessageId = Just (integerMessageId 1)
            , imageUrls = ["media:image"]
            , text = ""
            }
        steerFile = MessageFile{name = "notes.txt", ref = "media:file"}
        fileSteer =
          message
            { messageId = Just (integerMessageId 6)
            , replyToMessageId = Just (integerMessageId 1)
            , files = [steerFile]
            , text = ""
            }
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads)
      steer{digest = emptyMessageDigest{chatIsAllowed = kind == ChatPrivate, senderIsAllowed = kind == ChatGroup}}
    drainActiveThreadSteers active >>= liftIO . assertBool "the other chat-kind allowlist must not admit steering" . null
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) steer
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) imageSteer
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) fileSteer
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads otherSender
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) askCommand
    drainActiveThreadSteers active
  let prefix = if kind == ChatGroup then "Alice (@200): " else ""
  map (.text) queued @?= map (prefix <>) ["change direction", "请根据图片回答。", "附件：notes.txt (media:file)\n", "!ask start over"]
  map messageInputImageUrls queued @?= [[], ["media:image"], [], []]
  map messageInputFiles queued @?= [[], [], [MessageFile{name = "notes.txt", ref = "media:file"}], []]
  IORef.readIORef answers >>= assertBool "other sender should continue from the active snapshot" . null

testGroupReplyDoesNotContinueFinishedUserAlias :: IO ()
testGroupReplyDoesNotContinueFinishedUserAlias = do
  let parentId = "80001"
      parentMessage =
        askHandlerMessage
          { digest = askHandlerMessage.digest{senderIsSuperuser = False}
          , text = "krkr hi"
          }
      parentTranscript =
        appendAssistant "hi" (startWithUser "krkr hi")
      referenced =
        ReferencedMessage
          { messageId = Just parentId
          , senderDisplayName = Just "Alice"
          , senderIdentifier = parentMessage.senderId
          , senderIsBot = False
          , text = "krkr hi"
          , imageUrls = []
          , files = []
          }
      followUp :: IncomingMessage
      followUp =
        askHandlerMessage
          { messageId = Just "70002"
          , senderId = Just "another-user"
          , digest = askHandlerMessage.digest{senderIsSuperuser = False}
          , replyToMessageId = Just parentId
          , text = "follow up"
          }
  answers <- IORef.newIORef []
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  rendered <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    (Just captured)
    answers
    (ChatMock Nothing Nothing Nothing)
    (Just referenced)
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer") do
      threads <- newThreadStore
      active <- fromMaybe (error "expected active thread") <$>
        rememberActiveThread threads "test-run" Nothing (Just (threadMessageKey parentMessage parentId)) parentMessage "krkr hi" (Concurrency.Handle (Concurrency.Id 1)) parentTranscript
      finishActiveThread threads active parentTranscript
      runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) followUp
  IORef.readIORef captured >>= assertBool "replying to a finished user alias should not call the LLM" . null

testAskHandlerContinuesFinishedBotReply :: IO ()
testAskHandlerContinuesFinishedBotReply = do
  let botReplyId = "900"
      followUp =
        askHandlerMessage
          { kind = ChatPrivate
          , messageId = Just "70002"
          , senderId = Just "another-user"
          , replyToMessageId = Just botReplyId
          , text = "再见"
          }
  answers <- IORef.newIORef [chatAnswer "你好" [], chatAnswer "再见" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  replies <- IORef.newIORef ([] :: [Text])
  rendered <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    (Just captured)
    answers
    (ChatMock (Just replies) (Just botReplyId) Nothing)
    Nothing
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer") do
      threads <- newThreadStore
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
      linked <- lookupThreadTranscript threads (threadMessageKey askHandlerMessage botReplyId)
      liftIO $ assertBool "first bot reply should be a finished thread alias" (isJust linked)
      liftIO $ assertBool "persisted transcript should not contain a system prompt" $
        all ((/= "system") . (.role)) (maybe [] (Foldable.toList . (.messages)) linked)
      rememberThreadTranscript threads (Just (threadMessageKey askHandlerMessage botReplyId)) $
        appendAssistant "你好" (startWithSystemAndUser "legacy memory for sender 20001" "krkr 看下我的头像")
      runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads followUp
  IORef.readIORef replies >>= (@?= ["你好", "再见"])
  requests <- IORef.readIORef captured
  case requests of
    [_first, continued] -> do
      chatMessageTextsByRole "assistant" continued @?= ["你好"]
      assertElem "再见" (chatMessageTextsByRole "user" continued)
      case chatMessageTextsByRole "system" continued of
        [systemPrompt] -> do
          assertBool "continued request uses the current sender" ("- sender_id: another-user" `Text.isInfixOf` systemPrompt)
          assertBool "continued request drops the original sender context" (not ("- sender_id: 20001" `Text.isInfixOf` systemPrompt))
          assertBool "continued request drops a legacy persisted system prompt" (not ("legacy memory" `Text.isInfixOf` systemPrompt))
        other ->
          assertFailure [i|expected one rebuilt system prompt, got #{show other :: String}|]
    other ->
      assertFailure [i|expected two bot-reply model requests, got #{length other}|]

testThreadReplyAdmission :: IO ()
testThreadReplyAdmission =
  for_ [ChatPrivate, ChatGroup] \kind ->
    for_ [True, False] \allowed ->
      for_ [False, True] \withImage -> do
        let parentId = "900"
            followUp = testMessage
              { kind
              , replyToMessageId = Just parentId
              , text = "follow up"
              , digest = emptyMessageDigest
                  { chatIsAllowed = if kind == ChatGroup then allowed else not allowed
                  , senderIsAllowed = if kind == ChatPrivate then allowed else not allowed
                  }
              }
            imageRef = "media:mf_prior_image"
            history = appendAssistant
              (if withImage then ReplyBody.imageDirective imageRef else "previous answer")
              (startWithUser "previous prompt")
        answers <- IORef.newIORef [chatAnswer "follow-up answer" []]
        captured <- IORef.newIORef []
        replies <- IORef.newIORef []
        runAgentCapturingMessages captured answers (ChatMock (Just replies) (Just "901") Nothing) do
          threads <- newThreadStore
          rememberThreadTranscript threads (Just (threadMessageKey followUp parentId)) history
          if allowed
            then runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads followUp
            else do
              before <- Concurrency.list
              runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig threads) followUp
              snapshotAfter <- Concurrency.list
              liftIO $ assertEqual "denied replies must not start background work"
                (map (.id) before.entries) (map (.id) snapshotAfter.entries)
        IORef.readIORef replies >>= (@?= ["follow-up answer" | allowed])
        requests <- IORef.readIORef captured
        length requests @?= if allowed then 1 else 0
        when (allowed && withImage) $
          assertBool "the continued request retains the bot image" (imageRef `Text.isInfixOf` jsonText requests)

testLLMFailureReplyLinksThread :: IO ()
testLLMFailureReplyLinksThread = do
  answers <- IORef.newIORef [error "simulated LLM failure"]
  replies <- IORef.newIORef []
  linked <- runAgentWith answers (ChatMock (Just replies) (Just "900") Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
    lookupThreadTranscript threads (threadMessageKey askHandlerMessage "900")
  assertBool "failure reply should resolve to the original thread" (isJust linked)
  sent <- IORef.readIORef replies
  assertBool "expected an LLM failure reply" (any ("LLM request failed:" `Text.isPrefixOf`) sent)

testGenerateImageToolPassesImageRequestOptions :: IO ()
testGenerateImageToolPassesImageRequestOptions = do
  let generatedMediaRef = "media:mf_generated"
      generatedImage = "[image] " <> generatedMediaRef
      expectedOptions = (imageOptions "high" "1024x1536" "transparent" "low"){LLM.outputFormat = Just "gif", LLM.frameCount = Just 12, LLM.frameDurationMs = Just 150}
      args =
        Aeson.object
          [ "prompt" Aeson..= ("draw a glass tower" :: Text)
          , "output_format" Aeson..= (" GIF " :: Text)
          , "frame_count" Aeson..= (12 :: Int)
          , "frame_duration_ms" Aeson..= (150 :: Int)
          , "quality" Aeson..= (" high " :: Text)
          , "size" Aeson..= ("1024x1536" :: Text)
          , "background" Aeson..= ("transparent" :: Text)
          , "moderation" Aeson..= ("low" :: Text)
          ]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "image_generate" args]
    , chatAnswer "done" []
    ]
  generateCalls <- IORef.newIORef ([] :: [ImageGenerateCall])
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, transcript) <- runAgentWithImageGenerate answers generateCalls generatedImage (ChatMock (Just replies) (Just "48") Nothing) do
    runAgentWithToolMessageCapture 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "draw this") recorded remembered
  answer @?= "done"
  IORef.readIORef generateCalls >>= (@?= [ImageGenerateCall "draw a glass tower" [] expectedOptions])
  IORef.readIORef replies >>= assertElem generatedImage
  IORef.readIORef recorded >>= assertElem generatedImage
  assertBool "tool result should include generated media id" (generatedMediaRef `Text.isInfixOf` Text.unlines (toolOutputs transcript))
  decodedToolResults (toList transcript.messages) @?=
    [Aeson.object ["result" Aeson..= ("ok" :: Text), "message_id" Aeson..= ("48" :: Text), "media_id" Aeson..= generatedMediaRef]]
  imageContextUrls transcript @?= [generatedMediaRef]

testImageToolsRejectInvalidAnimation :: IO ()
testImageToolsRejectInvalidAnimation =
  for_
    [ ("image_generate", ["output_format" Aeson..= ("gif" :: Text), "frame_count" Aeson..= (65 :: Int)], "frame_count")
    , ("image_generate", ["output_format" Aeson..= ("gif" :: Text), "frame_duration_ms" Aeson..= (19 :: Int)], "frame_duration_ms")
    , ("image_generate", ["output_format" Aeson..= ("png" :: Text), "frame_count" Aeson..= (9 :: Int)], "require")
    , ("image_edit", ["output_format" Aeson..= (" GIF " :: Text)], "not image_edit")
    ] $ \(name, fields, expectedError) -> do
      answers <- IORef.newIORef
        [ chatAnswer "" [toolCall "call-1" name (Aeson.object (["prompt" Aeson..= ("loop" :: Text)] <> fields))]
        , chatAnswer "done" []
        ]
      calls <- IORef.newIORef ([] :: [ImageGenerateCall])
      (_, transcript) <- runAgentWithImageGenerate answers calls "[image] media:unexpected" (ChatMock Nothing Nothing Nothing) $
        runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "loop")
      IORef.readIORef calls >>= (@?= [])
      assertBool "invalid animation produces an argument error" (expectedError `Text.isInfixOf` Text.unlines (toolOutputs transcript))

testViewImageToolCachesImageForContext :: IO ()
testViewImageToolCachesImageForContext =
  withSQLiteTempPath "view-image" \dbPath ->
    withTempDir "view-image-media" \dir -> do
      let cacheDir = dir </> "cache"
          cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = cacheDir}
          imageUrl = "data:image/png;base64,iVBORw0KGgpmYWtl" :: Text
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
      runResult <- runEff $ runStack do
        runner <- AgentTool.startTool ImageTools.viewImageTool agentContext
        runner testToolCallMetadata (Aeson.object ["url" Aeson..= imageUrl])
      toolResult <- either assertFailure pure runResult
      case toolResult of
        Agent.ToolSucceeded{content, imageUrls} -> do
          case imageUrls of
            [mediaRef] -> do
              assertBool "expected cached media ref" ("media:" `Text.isPrefixOf` mediaRef)
              Aeson.decodeStrict' (TextEncoding.encodeUtf8 content) @?=
                Just (Aeson.object ["result" Aeson..= ("ok" :: Text), "media_id" Aeson..= mediaRef])
            other ->
              assertFailure [i|expected one image context ref, got #{show other :: String}|]
        Agent.ToolFailed{failure} ->
          assertFailure [i|image_cache failed: #{show failure :: String}|]

testViewImageToolRejectsLocalFileUrls :: IO ()
testViewImageToolRejectsLocalFileUrls =
  withSQLiteTempPath "view-image-local-file" \dbPath ->
    withTempDir "view-image-local-file-media" \dir -> do
      let cacheDir = dir </> "cache"
          secretPath = dir </> "secret.png"
          fileRef = "file://" <> Text.pack secretPath
          cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = cacheDir}
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
      runResult <- runEff $ runStack do
        void Media.mediaCacheStats
        FSByteString.writeFile secretPath "secret"
        runner <- AgentTool.startTool ImageTools.viewImageTool agentContext
        result <- runner testToolCallMetadata (Aeson.object ["url" Aeson..= fileRef])
        cached <- Media.mediaRefForSource fileRef
        pure (result, cached)
      (result, cached) <- either assertFailure pure runResult
      cached @?= Nothing
      case result of
        Agent.ToolFailed{} -> pure ()
        Agent.ToolSucceeded{} -> assertFailure "image_view accepted a local file URL"

testReadMediaTextToolReadsCachedSlices :: IO ()
testReadMediaTextToolReadsCachedSlices =
  withSQLiteTempPath "read-media-text" \dbPath ->
    withTempDir "read-media-text-cache" \dir -> do
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          content = "abcdefg" :: Text
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
      runResult <- runEff $ runStack do
        mediaRef <- Media.storeMediaObject Media.MediaObject
          { bytes = Q.fromStrict (TextEncoding.encodeUtf8 content)
          , mimeType = "text/plain; charset=utf-8"
          , sourceName = Just "sample.txt"
          }
        let mediaId = maybe "" (\ref -> fromMaybe ref (Text.stripPrefix "media:" ref)) mediaRef
        runner <- AgentTool.startTool MediaTools.readMediaTextTool agentContext
        result <- runner testToolCallMetadata (Aeson.object
          [ "media_id" Aeson..= mediaId
          , "offset" Aeson..= (2 :: Int)
          , "size" Aeson..= (3 :: Int)
          ])
        pure (mediaRef, result)
      (mediaRef, result) <- either assertFailure pure runResult
      let tool = MediaTools.readMediaTextTool :: BotTool (Eff AgentStack)
      assertBool "expected stored media ref" (maybe False ("media:mf_" `Text.isPrefixOf`) mediaRef)
      AgentTool.toolIsNoisy tool @?= False
      assertBool "media_text should be available to everyone" (AgentTool.toolAllowed tool agentContext)
      case result of
        Agent.ToolSucceeded{content = output} -> do
          assertBool "tool output should include requested slice" ("\"content\":\"cde\"" `Text.isInfixOf` output)
          assertBool "tool output should include returned count" ("\"returned_chars\":3" `Text.isInfixOf` output)
          assertBool "tool output should include total chars" ("\"total_chars\":7" `Text.isInfixOf` output)
        Agent.ToolFailed{failure} ->
          assertFailure [i|media_text failed: #{show failure :: String}|]

testMediaToFileReturnsCachePath :: IO ()
testMediaToFileReturnsCachePath =
  withSQLiteTempPath "media-to-file" \dbPath ->
    withTempDir "media-to-file-cache" \dir -> do
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
      runResult <- runEff $ runStack do
        mediaRef <- fromMaybe (error "expected media ref") <$> Media.storeMediaObject Media.MediaObject
          { bytes = Q.fromStrict "file bytes"
          , mimeType = "application/octet-stream"
          , sourceName = Just "sample.bin"
          }
        expectedPath <- fromMaybe (error "expected local media path") <$> Media.localMediaPath mediaRef
        runner <- AgentTool.startTool MediaTools.mediaToFileTool agentContext
        result <- runner testToolCallMetadata (Aeson.object ["media_id" Aeson..= mediaRef])
        pure (expectedPath, result)
      (expectedPath, result) <- either assertFailure pure runResult
      case result of
        Agent.ToolSucceeded{content, imageUrls} -> do
          assertBool "tool output should contain the cache path" (Text.pack expectedPath `Text.isInfixOf` content)
          imageUrls @?= []
        Agent.ToolFailed{failure} ->
          assertFailure [i|media_to_file failed: #{show failure :: String}|]

testGenerateAudioToolUsesConfiguredAudioOptions :: IO ()
testGenerateAudioToolUsesConfiguredAudioOptions = do
  let generatedAudio = "data:audio/mp3;base64,generated"
      expectedOptions = LLM.defaultAudioRequestOptions
      args =
        Aeson.object
          [ "prompt" Aeson..= ("say hello" :: Text)
          , "voice" Aeson..= (" verse " :: Text)
          , "format" Aeson..= ("mp3" :: Text)
          , "speed" Aeson..= (1.25 :: Double)
          , "instructions" Aeson..= (" speak warmly " :: Text)
          ]
  generateCalls <- IORef.newIORef ([] :: [AudioGenerateCall])
  audioReplies <- IORef.newIORef ([] :: [(Text, Maybe Text)])
  result <- runEff $
    LLMTest.runLLMWith
      (\_ -> S.yield "unused text stream answer" $> "unused text stream answer")
      (\_ _ -> S.yield "unused image answer" $> "unused image answer")
      (\_ _ _ _ -> S.yield "unused image edit answer" $> "unused image edit answer")
      (\options messages -> do
          liftIO $ IORef.modifyIORef' generateCalls (<> map (audioGenerateCall options) messages)
          S.yield generatedAudio
          pure generatedAudio)
      (\_ _ -> S.each ["to", "ol"] $> chatAnswer "tool" []) $
      Chat.runChatWith defaultAgentMockChatDriver { agentReplyAudio = \_ audioRef caption -> do
          liftIO $ IORef.modifyIORef' audioReplies (<> [(audioRef, caption)])
          pure (Right "50")
        } do
          runner <- AgentTool.startTool AudioTools.generateAudioTool agentContext
          runner testToolCallMetadata args
  case result of
    Agent.ToolSucceeded{content} ->
      assertBool "tool result should describe sent audio" ("Generated and sent audio message id" `Text.isInfixOf` content)
    Agent.ToolFailed{failure} ->
      assertFailure [i|expected audio generation success, got #{show failure :: String}|]
  IORef.readIORef generateCalls >>= (@?= [AudioGenerateCall "say hello" expectedOptions])
  IORef.readIORef audioReplies >>= (@?= [(generatedAudio, Nothing)])
  let tool = AudioTools.generateAudioTool :: BotTool (Eff '[Chat.Chat, LLM.LLM])
  AgentTool.toolIsNoisy tool @?= True

testEditImageToolPassesImageRequestOptions :: IO ()
testEditImageToolPassesImageRequestOptions = do
  let inputImage = "https://example.test/input.png"
      editedMediaRef = "media:mf_cinematic"
      editedImage = "[image] " <> editedMediaRef
      expectedOptions = (imageOptions "medium" "1536x1024" "opaque" "auto"){LLM.outputFormat = Just "jpeg"}
      message = testMessageWithImages [inputImage]
      args =
        Aeson.object
          [ "prompt" Aeson..= ("make it cinematic" :: Text)
          , "output_format" Aeson..= ("jpeg" :: Text)
          , "quality" Aeson..= ("medium" :: Text)
          , "size" Aeson..= ("1536x1024" :: Text)
          , "background" Aeson..= (" opaque " :: Text)
          , "moderation" Aeson..= ("auto" :: Text)
          ]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "image_edit" args]
    , chatAnswer "done" []
    ]
  editCalls <- IORef.newIORef ([] :: [ImageEditCall])
  replies <- IORef.newIORef ([] :: [Text])
  recorded <- IORef.newIORef ([] :: [Text])
  remembered <- IORef.newIORef ([] :: [Maybe MessageId])
  (answer, transcript) <- runAgentWithImageEdit answers editCalls editedImage (ChatMock (Just replies) (Just "49") Nothing) do
    runAgentWithToolMessageCapture 4 (agentContext{Agent.message = message, Agent.input = inputWithImages message.text message.imageUrls}) AgentTools.defaultTools (startWithEnabledTools ["work"] "edit this") recorded remembered
  answer @?= "done"
  IORef.readIORef editCalls >>= (@?= [ImageEditCall "make it cinematic" [inputImage] Nothing expectedOptions])
  IORef.readIORef replies >>= assertElem editedImage
  IORef.readIORef recorded >>= assertElem editedImage
  assertBool "tool result should include edited media id" (editedMediaRef `Text.isInfixOf` Text.unlines (toolOutputs transcript))
  decodedToolResults (toList transcript.messages) @?=
    [Aeson.object ["result" Aeson..= ("ok" :: Text), "message_id" Aeson..= ("49" :: Text), "media_id" Aeson..= editedMediaRef]]
  imageContextUrls transcript @?= [editedMediaRef]

imageOptions :: Text -> Text -> Text -> Text -> LLM.ImageRequestOptions
imageOptions quality size background moderation =
  LLM.defaultImageRequestOptions
    { LLM.quality = Just quality
    , LLM.size = Just size
    , LLM.background = Just background
    , LLM.moderation = Just moderation
    }

testAgentRequestMergesCurrentMessageContextIntoSystemPrompt :: IO ()
testAgentRequestMergesCurrentMessageContextIntoSystemPrompt = do
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4
      (agentContext
        { Agent.systemContext = Text.unlines
            [ "Current message context:"
            , "- platform: PlatformQQ"
            , "- bot_id: 20002"
            , "- sender_id: 20001"
            ]
        })
      AgentTools.defaultTools
      (startWithSystemAndUser "base system prompt" "hello")
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just (message : secondMessage : _) -> do
      message.role @?= "system"
      assertBool "second request message is not system" (secondMessage.role /= "system")
      case message.content of
        Just (LLM.TextContent content) -> do
          assertBool "system context preserves configured prompt" ("base system prompt" `Text.isInfixOf` content)
          assertBool "system context contains bot id" ("- bot_id: 20002" `Text.isInfixOf` content)
          assertBool "system context contains sender id" ("- sender_id: 20001" `Text.isInfixOf` content)
        other ->
          assertFailure [i|expected text system content, got #{show other :: String}|]
    other ->
      assertFailure [i|expected at least two captured LLM request messages, got #{show (requestRoles <$> other) :: String}|]

testAgentCompactsOldTranscriptContextBeforeModelTurn :: IO ()
testAgentCompactsOldTranscriptContextBeforeModelTurn = do
  answers <- IORef.newIORef
    [ chatAnswerWithUsage highTokenUsage "" [toolCall "call-1" "message_info" (Aeson.object [])]
    , chatAnswerWithUsage (LLM.TokenUsage 500 50 550 (Just 100)) "summary" []
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  let Transcript enabledPrefix = startWithEnabledTools ["chat"] "message 1"
      oldReply = LLMTypes.ChatMessage "assistant" (Just (LLM.TextContent "old reply")) [] Nothing
        (Just (LLMTypes.ProviderState "gemini" [Aeson.String "opaque-marker"]))
      longTranscript = Transcript
        (enabledPrefix <> Seq.singleton oldReply <> Seq.fromList [LLM.userText [i|message #{index}|] | index <- [2 .. 51 :: Int]])
  records <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    timings <- ToolTiming.newToolTimings
    let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000 agentRun
    _ <- S.mapM_ (\_ -> pure ()) (Agent.agentStream program longTranscript)
    AgentAudit.queryRunAudit (Agent.runIdOf agentRun)
  requests <- IORef.readIORef captured
  case requests of
    [_, summaryRequest, _] -> assertBool "summary excludes opaque provider state"
      (not ("opaque-marker" `Text.isInfixOf` TextEncoding.decodeUtf8 (LazyByteString.toStrict (Aeson.encode summaryRequest))))
    _ -> assertFailure "expected summary request"
  case requests of
    [_firstModelRequest, _summaryRequest, compactedRequest] ->
      case compactedRequest of
        summaryMessage : remainingMessages -> do
          summaryMessage.role @?= "system"
          case summaryMessage.content of
            Just (LLM.TextContent content) ->
              assertBool "compacted summary is included" ("The earlier transcript was compacted." `Text.isInfixOf` content)
            other ->
              assertFailure [i|expected compacted summary text, got #{show other :: String}|]
          length remainingMessages @?= 22
          assertBool "retained messages include the recent tool exchange" ("tool" `elem` map (.role) remainingMessages)
          AgentTool.toolEnableTagRequests (Transcript (Seq.fromList compactedRequest)) @?= [["chat"]]
        other ->
          assertFailure [i|expected compacted request messages, got #{show other :: String}|]
    other ->
      assertFailure [i|expected first request, summary request, and compacted request, got #{length other}|]
  assertBool "context compaction records its own token usage" $
    any
      (\case
        AgentAudit.ContextCompacted{tokenUsage = Just usage} ->
          usage == LLM.TokenUsage 500 50 550 (Just 100)
        _ -> False
      )
      (map (.event) records)

testRecursiveTranscriptExternalizesModelView :: IO ()
testRecursiveTranscriptExternalizesModelView = do
  let canonical = Transcript (Seq.fromList
        [ LLM.systemText "system"
        , LLM.userText (Text.replicate 100 "old")
        , LLM.assistantText "old answer"
        , LLM.userText "current"
        ])
      projected = RecursiveTranscript.externalizeTranscript 1 canonical
  length canonical.messages @?= 4
  map (.role) (toList projected.messages) @?= ["system", "system", "user"]
  case toList projected.messages of
    [_, notice, current] -> do
      assertBool "projection advertises transcript retrieval" ("transcript tool" `Text.isInfixOf` plainMessageContent notice)
      plainMessageContent current @?= "current"
    _ -> assertFailure "expected system prefix, externalization notice, and current user turn"
  where
    plainMessageContent LLM.ChatMessage{content = Just (LLM.TextContent text)} = text
    plainMessageContent _ = ""

testRecursiveTranscriptRecordsEveryFlush :: IO ()
testRecursiveTranscriptRecordsEveryFlush = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "noop-1" "noop" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  let noop =
        AgentTool.withDescription "No operation."
          $ AgentTool.tool "noop" AgentTool.noArguments (pure (Agent.toolText "ok"))
      canonical = Transcript (Seq.fromList
        [ LLM.systemText "system"
        , LLM.userText (Text.replicate 20 "hidden history ")
        , LLM.assistantText "old answer"
        , LLM.userText "current question"
        ])
  records <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 2 agentContext [noop]
    timings <- ToolTiming.newToolTimings
    let configured = Agent.defaultRuntimeWithStrategy timings AgentAudit.agentAuditObserver AgentTypes.RecursiveTranscript 1 runtime
    _ <- S.toList $ Agent.agentStream configured canonical
    AgentAudit.queryRecentAuditRecords 20
  let flushCount = length
        [ ()
        | AgentAudit.AgentAuditRecord{event = AgentAudit.RecursiveTranscriptFlushed{}} <- records
        ]
      events = [event | AgentAudit.AgentAuditRecord{event} <- records]
  unless (flushCount == 2) $
    assertFailure [i|expected 2 recursive transcript flushes, got #{flushCount}: #{show events :: String}|]
  [contextStrategy | AgentAudit.AgentAuditRecord{event = AgentAudit.AgentRunStarted{contextStrategy}} <- records]
    @?= [Just "recursive_transcript"]

testRecursiveTranscriptQueryLaunchesNestedChildren :: IO ()
testRecursiveTranscriptQueryLaunchesNestedChildren = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "root-query" "transcript" queryArguments]
    , chatAnswer "" [toolCall "child-query" "transcript" queryArguments]
    , chatAnswer "" [toolCall "grandchild-read" "transcript" (Aeson.object
        [ "op" Aeson..= ("read" :: Text)
        , "start_message" Aeson..= (0 :: Int)
        , "message_count" Aeson..= (4 :: Int)
        ])]
    , chatAnswer "grandchild found the evidence" []
    , chatAnswer "child synthesized the evidence" []
    , chatAnswer "root finished" []
    ]
  let canonical = Transcript (Seq.fromList
        [ LLM.systemText "system"
        , LLM.userText "old requirement"
        , LLM.assistantText "old response"
        , LLM.userText "current question"
        ])
  (finalText, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) $
    runTestAgent 6 agentContext AgentTools.defaultTools canonical
  finalText @?= "root finished"
  assertBool "root receives the recursive child answer" $
    any ("child synthesized the evidence" `Text.isInfixOf`) (toolOutputs transcript)
  assertBool "all nested model responses were consumed" . null =<< IORef.readIORef answers
  where
    queryArguments = Aeson.object
      [ "op" Aeson..= ("query" :: Text)
      , "start_message" Aeson..= (0 :: Int)
      , "message_count" Aeson..= (4 :: Int)
      , "prompt" Aeson..= ("What requirement was mentioned?" :: Text)
      ]

testRecursiveTranscriptChildReadsHiddenEvidence :: IO ()
testRecursiveTranscriptChildReadsHiddenEvidence = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "root-query" "transcript" (Aeson.object
        [ "op" Aeson..= ("query" :: Text)
        , "start_message" Aeson..= (1 :: Int)
        , "message_count" Aeson..= (2 :: Int)
        , "prompt" Aeson..= ("Recover the hidden requirement." :: Text)
        ])]
    , chatAnswer "" [toolCall "child-read" "transcript" (Aeson.object
        [ "op" Aeson..= ("read" :: Text)
        , "start_message" Aeson..= (0 :: Int)
        , "message_count" Aeson..= (2 :: Int)
        ])]
    , chatAnswer "child recovered it" []
    , chatAnswer "root finished" []
    ]
  let canonical = Transcript (Seq.fromList
        [ LLM.systemText "system"
        , LLM.userText (Text.replicate 20 "hidden canonical evidence ")
        , LLM.assistantText "old answer"
        , LLM.userText "current question"
        ])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runtime <- startTestRuntime 6 agentContext [TranscriptTools.transcriptTool]
    timings <- ToolTiming.newToolTimings
    let configured = Agent.defaultRuntimeWithStrategy timings AgentAudit.agentAuditObserver AgentTypes.RecursiveTranscript 1 runtime
    _ S.:> result <- S.toList $ Agent.agentStream configured canonical
    pure result.finalText
  requests <- IORef.readIORef captured
  case requests of
    rootRequest : _ : childAfterRead : _ -> do
      assertBool "root model view externalizes old evidence" $
        not ("hidden canonical evidence" `Text.isInfixOf` requestText rootRequest)
      assertBool "child transcript tool remains bound to canonical evidence" $
        "hidden canonical evidence" `Text.isInfixOf` requestText childAfterRead
    _ -> assertFailure [i|expected four model requests, got #{length requests}|]

testTranscriptSearchRegex :: IO ()
testTranscriptSearchRegex = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "search" "transcript" (Aeson.object
        [ "op" Aeson..= ("search" :: Text)
        , "pattern" Aeson..= ("TODO-[0-9]+" :: Text)
        ])]
    , chatAnswer "done" []
    ]
  let transcript = Transcript (Seq.fromList
        [ LLM.userText "TODO-42 matched"
        , LLM.assistantText "NOTE-7 ignored"
        , LLM.userText "continue"
        ])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) $
    runTestAgent 3 agentContext [TranscriptTools.transcriptTool] transcript
  requests <- IORef.readIORef captured
  case requests of
    [_initial, afterSearch] -> do
      assertBool "matching message is returned" ("TODO-42 matched" `Text.isInfixOf` requestToolText afterSearch)
      assertBool "non-matching message is omitted" (not ("NOTE-7 ignored" `Text.isInfixOf` requestToolText afterSearch))
    _ -> assertFailure [i|expected two model requests, got #{length requests}|]

testTranscriptReadCapsRange :: IO ()
testTranscriptReadCapsRange = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "read" "transcript" (Aeson.object
        [ "op" Aeson..= ("read" :: Text)
        , "start_message" Aeson..= (0 :: Int)
        , "message_count" Aeson..= (1000 :: Int)
        ])]
    , chatAnswer "done" []
    ]
  let transcript = Transcript . Seq.fromList $
        [ LLM.userText [i|message-#{index}|]
        | index <- [0 :: Int .. 204]
        ]
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) $
    runTestAgent 3 agentContext [TranscriptTools.transcriptTool] transcript
  requests <- IORef.readIORef captured
  case requests of
    [_initial, afterRead] -> do
      assertBool "last included message is returned" ("message-199" `Text.isInfixOf` requestToolText afterRead)
      assertBool "messages beyond the cap are omitted" (not ("message-200" `Text.isInfixOf` requestToolText afterRead))
    _ -> assertFailure [i|expected two model requests, got #{length requests}|]

requestText :: [LLM.ChatMessage] -> Text
requestText = Text.unlines . mapMaybe messageText
  where
    messageText LLM.ChatMessage{content = Just (LLM.TextContent text)} = Just text
    messageText LLM.ChatMessage{content = Just (LLM.PartsContent parts)} =
      Just . Text.unlines $ mapMaybe partText parts
    messageText _ = Nothing
    partText (LLM.TextPart text) = Just text
    partText (LLM.ImageUrlPart url) = Just url

requestToolText :: [LLM.ChatMessage] -> Text
requestToolText = requestText . filter ((== "tool") . (.role))

testAgentAnnouncesContextCompaction :: IO ()
testAgentAnnouncesContextCompaction = do
  answers <- IORef.newIORef
    [ chatAnswerWithUsage highTokenUsage "" [toolCall "call-1" "message_info" (Aeson.object [])]
    , chatAnswerWithUsage (LLM.TokenUsage 500 50 550 (Just 100)) "summary" []
    , chatAnswer "done" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  let longTranscript =
        Transcript (Seq.fromList [LLM.userText [i|message #{index}|] | index <- [1 .. 51 :: Int]])
  _ <- runAgentWith answers (ChatMock (Just replies) (Just "46") Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    timings <- ToolTiming.newToolTimings
    let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000 agentRun
    _ <- S.mapM_ (\_ -> pure ()) (Agent.agentStream program longTranscript)
    pure ()
  sent <- IORef.readIORef replies
  sent @?= ["正在整理较早的对话上下文..."]

testAgentResumesNestedContinuations :: IO ()
testAgentResumesNestedContinuations = do
  let innerValue =
        Aeson.object
          [ "conclusion" Aeson..= ("inner complete" :: Text)
          , "evidence" Aeson..= ([1, 2] :: [Int])
          ]
      outerValue =
        Aeson.object
          [ "selected" Aeson..= ("outer" :: Text)
          , "nested" Aeson..= innerValue
          ]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "outer" "capture_continuation" (Aeson.object ["label" Aeson..= ("outer branch" :: Text)])]
    , chatAnswer "" [toolCall "inner" "capture_continuation" (Aeson.object ["label" Aeson..= ("inner branch" :: Text)])]
    , chatAnswer "" [toolCall "branch-tool" "message_info" (Aeson.object [])]
    , chatAnswer "" [toolCall "resume-inner" "resume_continuation" (Aeson.object ["continuation_id" Aeson..= ("inner" :: Text), "value" Aeson..= innerValue])]
    , chatAnswer "" [toolCall "resume-outer" "resume_continuation" (Aeson.object ["continuation_id" Aeson..= ("outer" :: Text), "value" Aeson..= outerValue])]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  ((answer, transcript), toolUses) <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 6 agentContext AgentTools.defaultTools
    timings <- ToolTiming.newToolTimings
    let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    outputs S.:> result <- S.toList (Agent.agentStream program (startWithUser "explore"))
    uses <- AgentAudit.queryRecentToolUses 10
    pure ((agentOutputText outputs, result.transcript), uses)
  answer @?= "done"
  map (.turn) toolUses @?= [1 .. 5]
  requests <- IORef.readIORef captured
  case requests of
    [_initial, _afterOuterCapture, _afterInnerCapture, _afterBranchTool, afterInnerResume, afterOuterResume] -> do
      let afterInnerJson = jsonText afterInnerResume
          afterOuterJson = jsonText afterOuterResume
      assertBool "inner resume discards its explored tool turn" (not ("branch-tool" `Text.isInfixOf` afterInnerJson))
      assertBool "inner resume returns the JSON value" (innerValue `elem` resumedContinuationValues afterInnerResume)
      assertBool "outer resume discards the inner continuation" (not ("\"inner\"" `Text.isInfixOf` afterOuterJson))
      assertBool "outer resume returns the nested JSON value" (outerValue `elem` resumedContinuationValues afterOuterResume)
    other ->
      assertFailure [i|expected six continuation model requests, got #{length other}|]
  let finalJson = jsonText transcript
  assertBool "durable transcript omits abandoned inner branch" (not ("branch-tool" `Text.isInfixOf` finalJson))
  assertBool
    "durable transcript keeps the outer resumed value"
    (outerValue `elem` resumedContinuationValues (Foldable.toList transcript.messages))

testAgentRejectsConcurrentContinuationCalls :: IO ()
testAgentRejectsConcurrentContinuationCalls = do
  calls <- IORef.newIORef (0 :: Int)
  answers <- IORef.newIORef
    [ chatAnswer ""
        [ toolCall "capture" "capture_continuation" (Aeson.object [])
        , toolCall "sibling" "side_effect" (Aeson.object [])
        ]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  let sideEffectTool =
        AgentTool.withDescription "record one execution"
        $ AgentTool.tool "side_effect" AgentTool.noArguments do
            liftIO $ IORef.modifyIORef' calls (+ 1)
            pure (Agent.toolText "executed")
      tools =
        [ ContinuationTools.captureContinuationTool
        , ContinuationTools.resumeContinuationTool
        , sideEffectTool
        ]
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 2 agentContext tools (startWithUser "capture and execute")
  IORef.readIORef calls >>= (@?= 0)
  requests <- IORef.readIORef captured
  case requests of
    [_initial, rejected] -> do
      let failures = chatMessageTextsByRole "tool" rejected
      length failures @?= 2
      assertBool "every sibling call is rejected" (all ("must be called alone" `Text.isInfixOf`) failures)
    other ->
      assertFailure [i|expected initial and rejected requests, got #{length other}|]

testAgentDoesNotInterceptUnexposedContinuationTools :: IO ()
testAgentDoesNotInterceptUnexposedContinuationTools = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "capture" "capture_continuation" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 2 agentContext [] (startWithUser "capture")
  requests <- IORef.readIORef captured
  case requests of
    [_initial, rejected] ->
      assertBool
        "normal registry rejects the unexposed control tool"
        (any ("Unknown tool: capture_continuation" `Text.isInfixOf`) (chatMessageTextsByRole "tool" rejected))
    other ->
      assertFailure [i|expected initial and rejected requests, got #{length other}|]

testAgentResumesContinuationAtToolLimit :: IO ()
testAgentResumesContinuationAtToolLimit = do
  let resumedValue = Aeson.object ["finished" Aeson..= True]
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "capture" "capture_continuation" (Aeson.object [])]
    , chatAnswer "" [toolCall "explore" "message_info" (Aeson.object [])]
    , chatAnswer "" [toolCall "resume" "resume_continuation" (Aeson.object ["continuation_id" Aeson..= ("capture" :: Text), "value" Aeson..= resumedValue])]
    , chatAnswer "done after resume" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  (answer, _) <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 3 agentContext AgentTools.defaultTools (startWithUser "explore within budget")
  answer @?= "done after resume"
  requests <- IORef.readIORef captured
  case requests of
    [_initial, _afterCapture, _afterExplore, afterResume] ->
      assertBool "resume at the limit returns its JSON value" (resumedValue `elem` resumedContinuationValues afterResume)
    other ->
      assertFailure [i|expected resume to reach a fourth model request, got #{length other}|]

testSteeringInterruptsWaits :: IO ()
testSteeringInterruptsWaits = for_ ["wait_any", "wait_all", "command"] \operation -> do
  answers <- IORef.newIORef $
    if operation == "command" then [] else
      [chatAnswer "" [toolCall "block" "block" (Aeson.object [])], chatAnswer "child evidence" []]
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    completed <- timeout 5_000_000 do
      started <- MVar.newEmptyMVar
      release <- MVar.newEmptyMVar
      waiting <- MVar.newEmptyMVar
      steer <- MVar.newEmptyMVar
      let block = AgentTool.tool "block" AgentTool.noArguments $
            MVar.putMVar started () *> MVar.readMVar release $> Agent.toolText "released"
      Agent.withRun 4 AgentTypes.ContextCompaction 1000000 superuserContext [] \runtime -> do
        let steering = Agent.SteeringControl
              { awaitPending = MVar.putMVar waiting () *> MVar.readMVar steer
              , drain = pure []
              , complete = pure Nothing
              }
            observed = Agent.withSteering steering runtime
            access = either (error . show) id (ResourceEffect.accessFromMessage superuserContext.message)
        (waitAction, queryAction, finishAction) <- if operation == "command" then do
          Right commandId <- Command.createAndStart access Nothing ResourceEffect.Init
            {message = superuserContext.message, arguments = ()} \_ _ ->
              MVar.putMVar started () *> MVar.readMVar release $> Right "command evidence"
          runner <- AgentTool.startTool ShellTools.commandTool superuserContext
          let call op = runner runtime.toolCallMetadata (Aeson.object
                ["op" Aeson..= (op :: Text), "command" Aeson..= commandId, "timeout_seconds" Aeson..= (60 :: Int)])
          pure (call "wait", call "query", call "wait")
        else do
          runner <- AgentTool.startTool (SubAgentTools.subagentTool [block]) superuserContext
          void $ runner runtime.toolCallMetadata (Aeson.object
            ["op" Aeson..= ("create" :: Text), "name" Aeson..= ("worker" :: Text), "ttl_minutes" Aeson..= (5 :: Int), "tools" Aeson..= (["block"] :: [Text])])
          void $ runner runtime.toolCallMetadata (Aeson.object
            ["op" Aeson..= ("send" :: Text), "resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("work" :: Text)])
          let waitAction = runner runtime.toolCallMetadata (Aeson.object
                ["op" Aeson..= operation, "resources" Aeson..= (["worker"] :: [Text])])
              queryAction = runner runtime.toolCallMetadata (Aeson.object
                ["op" Aeson..= ("query" :: Text), "resource" Aeson..= ("worker" :: Text)])
          pure (waitAction, queryAction, waitAction)
        MVar.takeMVar started
        waiter <- Async.async $ observed.aroundToolCall 1 (toolCall "wait" operation (Aeson.object [])) HList.HNil waitAction
        MVar.takeMVar waiting
        MVar.putMVar steer ()
        interrupted <- Async.wait waiter
        queried <- queryAction
        liftIO do
          assertBool "wait returns early" ((if operation == "command" then "running" else "interrupted_by_steering") `Text.isInfixOf` AgentTypes.toolResultContent interrupted)
          assertBool "work continues" ((if operation == "command" then "running" else "still generating") `Text.isInfixOf` AgentTypes.toolResultContent queried)
        MVar.putMVar release ()
        finished <- finishAction
        liftIO $ assertBool "result remains available" ("evidence" `Text.isInfixOf` AgentTypes.toolResultContent finished)
    liftIO $ assertBool ("wait wakes on steering: " <> Text.unpack operation) (isJust completed)

testSubagentSteeringWait :: IO ()
testSubagentSteeringWait = do
  answers <- IORef.newIORef []
  captured <- IORef.newIORef []
  runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    completed <- timeout 5_000_000 do
      release <- MVar.newEmptyMVar
      entered <- (MVar.newEmptyMVar :: Eff AgentStack (MVar.MVar ()))
      let access = either (error . show) id (ResourceEffect.accessFromMessage superuserContext.message)
      Right commandId <- Command.createAndStart access Nothing ResourceEffect.Init
        {message = superuserContext.message, arguments = ()} \_ _ ->
          MVar.readMVar release $> Right "command finished"
      liftIO $ IORef.writeIORef answers
        [ chatAnswer "" [toolCall "enable" "tool_enable" (Aeson.object ["tags" Aeson..= ["work" :: Text]])]
        , chatAnswer "" [toolCall "wait" "command" (Aeson.object
            ["op" Aeson..= ("wait" :: Text), "command" Aeson..= commandId, "timeout_seconds" Aeson..= (60 :: Int)])]
        , chatAnswer "steered child answer" []
        ]
      runner <- AgentTool.startTool (SubAgentTools.subagentTool [MetaTools.toolEnableTool, ShellTools.commandTool]) superuserContext
      let call op fields = runner testToolCallMetadata (Aeson.object (("op" Aeson..= (op :: Text)) : fields))
      void $ call "create"
        ["name" Aeson..= ("worker" :: Text), "ttl_minutes" Aeson..= (5 :: Int), "tools" Aeson..= (["command"] :: [Text])]
      interpose (\env -> \case
          request@Concurrency.Await{} -> void (MVar.tryPutMVar entered ()) *> passthrough env request
          request -> passthrough env request) $
        void $ call "send" ["resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("work" :: Text)]
      MVar.takeMVar entered
      steered <- call "steer" ["resource" Aeson..= ("worker" :: Text), "prompt" Aeson..= ("change direction" :: Text)]
      liftIO $ AgentTypes.toolResultContent steered @?= "Steer queued."
      result <- call "wait_any" ["resources" Aeson..= (["worker"] :: [Text])]
      liftIO $ assertBool "child resumes while command is blocked" ("steered child answer" `Text.isInfixOf` AgentTypes.toolResultContent result)
      MVar.putMVar release ()
      void $ ResourceEffect.destroy access commandId
    liftIO $ assertBool "subagent steering interrupts its wait" (isJust completed)
  requests <- IORef.readIORef captured
  case requests of
    [_, _, resumed] -> do
      chatMessageTextsByRole "user" resumed @?= ["work", "change direction"]
      assertBool "command snapshot precedes steering" (any ("running" `Text.isInfixOf`) (chatMessageTextsByRole "tool" resumed))
    _ -> assertFailure "expected exactly three subagent model turns"

testSteeringInterruptsTerminal :: IO ()
testSteeringInterruptsTerminal = do
  answers <- IORef.newIORef []
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    completed <- timeout 5_000_000 do
      entered <- (MVar.newEmptyMVar :: Eff AgentStack (MVar.MVar ()))
      wake <- MVar.newEmptyMVar
      cleaned <- MVar.newEmptyMVar
      never <- (MVar.newEmptyMVar :: Eff AgentStack (MVar.MVar (Either Text ACP.TerminalExitStatus)))
      Agent.withRun 4 AgentTypes.ContextCompaction 1000000 agentContext [] \runtime -> do
        let steering = Agent.SteeringControl
              { awaitPending = MVar.readMVar wake, drain = pure [], complete = pure Nothing }
            observed = Agent.withSteering steering runtime
            context = agentContext{Agent.message = testMessage{platform = PlatformACP, chatAliases = ["session"]}}
        runner <- AgentTool.startTool TerminalTools.terminalTool context
        waiter <- Async.async $ interpose (\env -> \case
            ACP.WaitForClientTerminalExit{} ->
              (MVar.putMVar entered () *> MVar.takeMVar never)
                `finally` MVar.putMVar cleaned ()
            request@ACP.KillClientTerminal{} -> do
              _ <- liftIO $ assertFailure "steering must not kill the terminal"
              passthrough env request
            request -> passthrough env request) $
          observed.aroundToolCall 1 (toolCall "wait" "terminal" (Aeson.object [])) HList.HNil $
            runner runtime.toolCallMetadata (Aeson.object
              ["action" Aeson..= ("wait_for_exit" :: Text), "terminal_id" Aeson..= ("terminal-1" :: Text)])
        MVar.takeMVar entered
        MVar.putMVar wake ()
        result <- Async.wait waiter
        cleanup <- MVar.tryTakeMVar cleaned
        liftIO do
          assertBool "terminal wait returns on steering" ("interrupted_by_steering" `Text.isInfixOf` AgentTypes.toolResultContent result)
          cleanup @?= Just ()
    liftIO $ assertBool "terminal wait interrupted promptly" (isJust completed)

testSteeringInterruptsJoin :: IO ()
testSteeringInterruptsJoin = for_ [False, True] \beforeWait -> do
  answers <- IORef.newIORef [chatAnswer "provisional" [], chatAnswer "after steering" [], chatAnswer "done" []]
  captured <- IORef.newIORef []
  runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    completed <- timeout 5_000_000 $
      Agent.withRun 5 AgentTypes.ContextCompaction 1000000 agentContext [] \runtime -> do
        release <- MVar.newEmptyMVar
        output <- MVar.newEmptyMVar
        waiting <- MVar.newEmptyMVar
        child <- Concurrency.fork "subagent" (MVar.readMVar release *> MVar.putMVar output "child evidence")
        AgentEffect.registerChild runtime.runId (AgentEffect.ChildRun "worker" child output)
        threads <- newThreadStore
        active <- fromMaybe (error "expected active thread") <$>
          rememberActiveThread threads runtime.runId Nothing (Just (messageKey 1)) testMessage "start" child (startWithUser "start")
        firstWait <- MVar.newMVar True
        let steerMessage = testMessage{messageId = Just (integerMessageId 2), replyToMessageId = Just (integerMessageId 1)}
            enqueue = enqueueActiveThreadSteer threads steerMessage (inputWithImages "change direction" []) >>= \accepted ->
              liftIO (assertBool "steering remains open during join" accepted)
            steering = Agent.SteeringControl
              { awaitPending = void (MVar.tryPutMVar waiting ()) *> awaitActiveThreadSteers active
              , drain = drainActiveThreadSteers active
              , complete = completeActiveThreadSteering active
              }
            observed = Agent.withSteering steering runtime
              { AgentCore.aroundControlCall = \turn call context action -> do
                  firstCall <- MVar.swapMVar firstWait False
                  when (beforeWait && firstCall) enqueue
                  runtime.aroundControlCall turn call context action
              , AgentCore.aroundModelTurn = \context agentState action -> do
                  when ("change direction" `elem` chatMessageTextsByRole "user" (transcriptMessagesList agentState.transcript)) do
                    pending <- lift (MVar.tryReadMVar output)
                    notReleased <- lift (MVar.tryPutMVar release ())
                    when notReleased do
                      liftIO $ pending @?= Nothing
                      lift (Concurrency.await child)
                  runtime.aroundModelTurn context agentState action
              }
        parent <- Async.async (S.toList (Agent.agentStream observed (startWithUser "start")))
        unless beforeWait (MVar.takeMVar waiting *> enqueue)
        _ S.:> result <- Async.wait parent
        liftIO do
          result.finalText @?= "done"
          let messages = transcriptMessagesList result.transcript
          chatMessageTextsByRole "user" messages @?= ["start", "change direction"]
          length (filter ("interrupted_by_steering" `Text.isInfixOf`) (chatMessageTextsByRole "tool" messages)) @?= 1
          length (filter ("child evidence" `Text.isInfixOf`) (chatMessageTextsByRole "tool" messages)) @?= 1
    liftIO $ assertBool "structured join resumes for steering" (isJust completed)

testAgentSteeringContinuesAfterFinalAnswer :: IO ()
testAgentSteeringContinuesAfterFinalAnswer = do
  answers <- IORef.newIORef [chatAnswer "first answer" [], chatAnswer "steered answer" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  drains <- IORef.newIORef [[], []]
  completions <- IORef.newIORef [Just [inputWithImages "change direction" []], Nothing]
  (outputs, transcript) <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    let steering =
          Agent.SteeringControl
            { Agent.awaitPending = MVar.newEmptyMVar >>= MVar.takeMVar
            , Agent.drain = liftIO (popSteering [] drains)
            , Agent.complete = liftIO (popSteering Nothing completions)
            }
    timings <- ToolTiming.newToolTimings
    let program = Agent.withSteering steering $ Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    streamOutputs S.:> result <- S.toList (Agent.agentStream program (startWithUser "start"))
    pure (streamOutputs, result.transcript)
  length [() | Agent.ReplyBoundary <- outputs] @?= 1
  requests <- IORef.readIORef captured
  case requests of
    [_initial, steered] -> do
      chatMessageTextsByRole "assistant" steered @?= ["first answer"]
      chatMessageTextsByRole "user" steered @?= ["start", "change direction"]
    other ->
      assertFailure [i|expected two steering model requests, got #{length other}|]
  chatMessageTextsByRole "assistant" (transcriptMessagesList transcript) @?= ["first answer", "steered answer"]

testAgentSteeringPreservesModelMiddleware :: IO ()
testAgentSteeringPreservesModelMiddleware = do
  answers <- IORef.newIORef [chatAnswer "first answer" [], chatAnswer "steered answer" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  drains <- IORef.newIORef [[], []]
  completions <- IORef.newIORef [Just [inputWithImages "change direction" []], Nothing]
  outsideTurns <- IORef.newIORef (0 :: Int)
  insideTurns <- IORef.newIORef (0 :: Int)
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    let steering =
          Agent.SteeringControl
            { Agent.awaitPending = MVar.newEmptyMVar >>= MVar.takeMVar
            , Agent.drain = liftIO (popSteering [] drains)
            , Agent.complete = liftIO (popSteering Nothing completions)
            }
        countModelTurns counter runtime =
          runtime
            { AgentCore.aroundModelTurn = \context agentState action -> do
                liftIO $ IORef.modifyIORef' counter (+ 1)
                runtime.aroundModelTurn context agentState action
            }
    timings <- ToolTiming.newToolTimings
    let program =
          (countModelTurns outsideTurns . Agent.withSteering steering . countModelTurns insideTurns)
            $ Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    void $ S.toList (Agent.agentStream program (startWithUser "start"))
  IORef.readIORef outsideTurns >>= (@?= 2)
  IORef.readIORef insideTurns >>= (@?= 2)

testAgentSteeringWaitsForToolResults :: IO ()
testAgentSteeringWaitsForToolResults = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "info" "message_info" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  drains <- IORef.newIORef [[], [inputWithImages "after the tool" []]]
  completions <- IORef.newIORef [Nothing]
  outputs <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    let steering =
          Agent.SteeringControl
            { Agent.awaitPending = MVar.newEmptyMVar >>= MVar.takeMVar
            , Agent.drain = liftIO (popSteering [] drains)
            , Agent.complete = liftIO (popSteering Nothing completions)
            }
    timings <- ToolTiming.newToolTimings
    let program = Agent.withSteering steering $ Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    streamOutputs S.:> _ <- S.toList (Agent.agentStream program (startWithUser "start"))
    pure streamOutputs
  length [() | Agent.ReplyBoundary <- outputs] @?= 0
  requests <- IORef.readIORef captured
  case requests of
    [_initial, afterTool] -> do
      map (.role) (drop 1 afterTool) @?= ["assistant", "tool", "user"]
      chatMessageTextsByRole "user" afterTool @?= ["start", "after the tool"]
    other ->
      assertFailure [i|expected two steering model requests, got #{length other}|]

testAgentSteeringClearsContinuations :: IO ()
testAgentSteeringClearsContinuations = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "capture" "capture_continuation" (Aeson.object [])]
    , chatAnswer "branch answer" []
    , chatAnswer "" [toolCall "resume" "resume_continuation" (Aeson.object ["continuation_id" Aeson..= ("capture" :: Text), "value" Aeson..= Aeson.Null])]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  drains <- IORef.newIORef [[], [], [], []]
  completions <- IORef.newIORef [Just [inputWithImages "keep this instruction" []], Nothing]
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 5 agentContext AgentTools.defaultTools
    let steering =
          Agent.SteeringControl
            { Agent.awaitPending = MVar.newEmptyMVar >>= MVar.takeMVar
            , Agent.drain = liftIO (popSteering [] drains)
            , Agent.complete = liftIO (popSteering Nothing completions)
            }
    timings <- ToolTiming.newToolTimings
    let program = Agent.withSteering steering $ Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    void $ S.toList (Agent.agentStream program (startWithUser "start"))
  requests <- IORef.readIORef captured
  case requests of
    [_initial, _captured, _steered, rejectedResume] ->
      assertBool
        "steering invalidates continuations captured before the user message"
        (any ("Continuation not found" `Text.isInfixOf`) (chatMessageTextsByRole "tool" rejectedResume))
    other ->
      assertFailure [i|expected four steering model requests, got #{length other}|]

testTypingNotificationRunsConcurrently :: IO ()
testTypingNotificationRunsConcurrently = do
  completed <-
    runEff
      . runTimeout
      . runConcurrent
      . runPrim
      . runTestLog
      . EffectfulResource.runResource
      . ConcurrencyManager.runConcurrencyManager
      $ do
          started <- MVar.newEmptyMVar
          blocked <- MVar.newEmptyMVar
          released <- MVar.newEmptyMVar
          Chat.runChatWith
            defaultAgentMockChatDriver
              { agentSetRunTyping = \_ runId -> \case
                  Just _ -> MVar.putMVar started runId >> MVar.takeMVar blocked
                  Nothing -> MVar.putMVar released runId
              }
            do
              runtime <- startTestRuntime maxBound agentContext []
              let result = Agent.Result
                    { runId = "typing-test"
                    , transcript = startWithUser "done"
                    , status = "done"
                    , finalText = "done"
                    , turnsUsed = 0
                    , tokenUsage = Nothing
                    }
              timeout 1_000_000 $ do
                void $ S.next $
                  (Agent.withTypingNotification runtime).aroundAgentRun
                    HList.HNil
                    (lift (MVar.takeMVar started >>= liftIO . (@?= runtime.runId)) >> pure result)
                MVar.takeMVar released >>= liftIO . (@?= runtime.runId)
  assertBool "agent action should not wait for typing HTTP" (isJust completed)

testAskHandlerSystemContextIncludesConfiguredBotAndSenderIds :: IO ()
testAskHandlerSystemContextIncludesConfiguredBotAndSenderIds = do
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just (message : secondMessage : _) -> do
      message.role @?= "system"
      assertBool "second request message is not system" (secondMessage.role /= "system")
      case message.content of
        Just (LLM.TextContent content) -> do
          assertBool "ask handler system context preserves configured prompt" ("base system prompt" `Text.isInfixOf` content)
          assertBool "ask handler system context contains configured bot id" ("- bot_id: 20002 (cosmobot's own platform user id)" `Text.isInfixOf` content)
          assertBool "ask handler system context contains sender id" ("- sender_id: 20001 (the platform user id of the user who sent this message)" `Text.isInfixOf` content)
        other ->
          assertFailure [i|expected text system content, got #{show other :: String}|]
    other ->
      assertFailure [i|expected at least two captured ask-handler LLM request messages, got #{show (requestRoles <$> other) :: String}|]

testAskHandlerSystemContextUsesMessageBotId :: IO ()
testAskHandlerSystemContextUsesMessageBotId = do
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    threads <- newThreadStore
    let cfg = askHandlerConfig{botIds = []}
        message = askHandlerMessage{digest = askHandlerMessage.digest{botId = Just "20002"}}
    runAskHandlersAndWait Agent.defaultToolConfig cfg threads message
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just (message : secondMessage : _) -> do
      message.role @?= "system"
      assertBool "second request message is not system" (secondMessage.role /= "system")
      case message.content of
        Just (LLM.TextContent content) -> do
          assertBool "ask handler system context contains message bot id" ("- bot_id: 20002 (cosmobot's own platform user id)" `Text.isInfixOf` content)
          assertBool "ask handler system context contains sender id" ("- sender_id: 20001 (the platform user id of the user who sent this message)" `Text.isInfixOf` content)
        other ->
          assertFailure [i|expected text system content, got #{show other :: String}|]
    other ->
      assertFailure [i|expected at least two captured ask-handler LLM request messages, got #{show (requestRoles <$> other) :: String}|]

testAskHandlerInjectsStartupSkillMetadata :: IO ()
testAskHandlerInjectsStartupSkillMetadata = withTempDir "skills-test" \skillsDir -> do
  createDirectoryIfMissing True (skillsDir </> "haskell")
  TextIO.writeFile (skillsDir </> "haskell" </> "SKILL.md") $
    Text.unlines
      [ "---"
      , "name: haskell-refactor"
      , "description: Improve Haskell modules safely."
      , "---"
      , "Full skill body is loaded only when needed."
      ]
  answers <- IORef.newIORef [chatAnswer "done" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessagesWithSkills (SkillsStore.SkillsConfig skillsDir) captured answers (ChatMock Nothing Nothing Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Just (message : _) ->
      case message.content of
        Just (LLM.TextContent content) -> do
          assertBool "skill metadata block is included" ("<SKILLS>" `Text.isInfixOf` content)
          assertBool "skill name is included" ("haskell-refactor" `Text.isInfixOf` content)
          assertBool "skill description is included" ("Improve Haskell modules safely." `Text.isInfixOf` content)
          assertBool "skill path is omitted" (not (Text.pack (skillsDir </> "haskell" </> "SKILL.md") `Text.isInfixOf` content))
        other ->
          assertFailure [i|expected text system content, got #{show other :: String}|]
    other ->
      assertFailure [i|expected captured ask-handler LLM request messages, got #{show (requestRoles <$> other) :: String}|]

testLoadSkillLoadsAdvertisedSkillInstructions :: IO ()
testLoadSkillLoadsAdvertisedSkillInstructions = withTempDir "skills-test" \skillsDir -> do
  let skillDir = skillsDir </> "haskell"
      skillPath = skillDir </> "SKILL.md"
      skillBody = "---\nname: haskell-refactor\n---\nUse small pure functions.\n"
  createDirectoryIfMissing True skillDir
  TextIO.writeFile skillPath skillBody
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "load_skill" (Aeson.object ["name" Aeson..= ("haskell-refactor" :: Text)])]
    , chatAnswer "" [toolCall "call-2" "load_skill" (Aeson.object ["name" Aeson..= ("missing" :: Text)])]
    , chatAnswer "done" []
    ]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessagesWithSkills (SkillsStore.SkillsConfig skillsDir) captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 3 agentContext AgentTools.defaultTools (startWithUser "refactor this")
  requests <- IORef.readIORef captured
  case requests of
    _ : secondRequest : thirdRequest : _ -> do
      assertBool "next model request includes skill body" $ or
        [ skillBody `Text.isInfixOf` content
        | message <- secondRequest
        , Just (LLM.TextContent content) <- [message.content]
        ]
      assertBool "unadvertised name is rejected" $ or
        [ toolOutputBody content == "Skill not found."
        | message <- thirdRequest
        , message.role == "tool"
        , Just (LLM.TextContent content) <- [message.content]
        ]
    other ->
      assertFailure [i|expected three model requests, got #{length other}|]

testLoadSkillAddsRelativeFileToContext :: IO ()
testLoadSkillAddsRelativeFileToContext =
  withTempDir "skill-file-context" \dir -> do
    let skillsDir = dir </> "skills"
        skillDir = skillsDir </> "reports"
        sourcePath = skillDir </> "assets" </> "report.txt"
        outsidePath = skillsDir </> "outside.txt"
    createDirectoryIfMissing True (takeDirectory sourcePath)
    let skillBody = "---\nname: reports\n---\n"
    TextIO.writeFile (skillDir </> "SKILL.md") skillBody
    TextIO.writeFile sourcePath "retained skill asset"
    TextIO.writeFile outsidePath "must not be imported"
    runResult <- runEff
      . runFileSystem
      . runConcurrent
      . runPrim
      . Skills.runSkills (SkillsStore.SkillsConfig skillsDir)
      $ do
        runner <- AgentTool.startTool SkillsTools.loadSkillTool agentContext
        loaded <- runner testToolCallMetadata (Aeson.object
          [ "name" Aeson..= ("reports" :: Text)
          , "path" Aeson..= ("assets/report.txt" :: Text)
          ])
        root <- runner testToolCallMetadata (Aeson.object
          [ "name" Aeson..= ("reports" :: Text)
          , "path" Aeson..= ("" :: Text)
          ])
        escaped <- runner testToolCallMetadata (Aeson.object
          [ "name" Aeson..= ("reports" :: Text)
          , "path" Aeson..= ("../outside.txt" :: Text)
          ])
        pure (AgentTypes.toolResultContent loaded, AgentTypes.toolResultContent root, AgentTypes.toolResultContent escaped)
    let (loaded, root, escaped) = runResult
    loaded @?= "retained skill asset"
    root @?= skillBody
    assertBool "parent traversal is rejected" ("outside" `Text.isInfixOf` Text.toLower escaped)
    assertBool "skill source file is retained" =<< doesFileExist sourcePath

testAgentAuditRecordsToolEvents :: IO ()
testAgentAuditRecordsToolEvents = do
  answers <- IORef.newIORef
    [ chatAnswerWithUsage highTokenUsage "" [toolCall "call-1" "fetch_url" (Aeson.object ["url" Aeson..= ("https://example.test" :: Text)])]
    , chatAnswer "done" []
    ]
  fetches <- IORef.newIORef (0 :: Int)
  (toolUses, records) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 (agentContext{Agent.toolConfig = Agent.defaultToolConfig{Agent.webFetch = True}}) [fakeWebFetchTool fetches]
    timings <- ToolTiming.newToolTimings
    let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    _ <- S.mapM_ (\_ -> pure ()) (Agent.agentStream program (startWithUser "fetch it"))
    (,) <$> AgentAudit.queryRecentToolUses 10 <*> AgentAudit.queryRecentAuditRecords 10
  case toolUses of
    [toolUse] -> do
      toolUse.toolName @?= "fetch_url"
      case toolUse.status of
        AgentAudit.ToolUseFinished{status} ->
          status @?= "ok"
        other ->
          assertFailure ("expected finished tool use, got " <> show other)
      toolUse.result @?= Just "fetched"
    _ ->
      assertFailure [i|expected one tool use, got #{length toolUses}|]
  assertBool "expected model token usage in audit records" (any hasHighTokenUsage records)
  assertBool "expected run start in audit records" (any (\case AgentAudit.AgentRunStarted{} -> True; _ -> False) (map (.event) records))
  assertBool "expected model start in audit records" (any (\case AgentAudit.ModelTurnStarted{} -> True; _ -> False) (map (.event) records))
  assertBool "expected run finish in audit records" (any (\case AgentAudit.AgentRunFinished{} -> True; _ -> False) (map (.event) records))

testAgentAuditDecodesLegacyRunStrategy :: Assertion
testAgentAuditDecodesLegacyRunStrategy = do
  let current = AgentAudit.AgentRunStarted
        { runId = "legacy-run"
        , messageId = Nothing
        , maxTurns = 8
        , exposedTools = []
        , contextStrategy = Just "context_compaction"
        }
      legacy = case Aeson.toJSON current of
        Aeson.Object object -> Aeson.Object (AesonKeyMap.delete "contextStrategy" object)
        value -> value
  case Aeson.fromJSON legacy of
    Aeson.Success AgentAudit.AgentRunStarted{contextStrategy} ->
      contextStrategy @?= Nothing
    other ->
      assertFailure [i|failed to decode legacy run start: #{show other :: String}|]

testSQLiteStoragePoolRunsActionsConcurrently :: IO ()
testSQLiteStoragePoolRunsActionsConcurrently =
  withSQLiteTempPath "storage-pool" \dbPath -> do
    concurrent <-
      runEff
        . runTimeout
        . runConcurrent
        . runPrim
        . StorageSQLite.runStorageSQLitePath dbPath
        $ withEffToIO (ConcUnlift Persistent Unlimited) \runInIO ->
            runInIO do
              firstStarted <- MVar.newEmptyMVar
              secondStarted <- MVar.newEmptyMVar
              release <- MVar.newEmptyMVar
              let holdConnection started =
                    StorageEffect.runSelda
                      . liftIO
                      $ runInIO do
                          MVar.putMVar started ()
                          MVar.takeMVar release
              firstWorker <- Async.async (holdConnection firstStarted)
              MVar.takeMVar firstStarted
              secondWorker <- Async.async (holdConnection secondStarted)
              startedTogether <- isJust <$> timeout 1_000_000 (MVar.takeMVar secondStarted)
              MVar.putMVar release ()
              unless startedTogether (MVar.takeMVar secondStarted)
              MVar.putMVar release ()
              Async.wait firstWorker
              Async.wait secondWorker
              pure startedTogether
    assertBool "separate pooled connections should execute concurrently" concurrent

testSQLiteImmediateTransactionsWait :: IO ()
testSQLiteImmediateTransactionsWait =
  withSQLiteTempPath "storage-immediate" \dbPath ->
    runEff
      . runTimeout
      . runConcurrent
      . runPrim
      . StorageSQLite.runStorageSQLitePath dbPath
      $ withEffToIO (ConcUnlift Persistent Unlimited) \runInIO ->
          runInIO do
            firstStarted <- MVar.newEmptyMVar
            secondStarted <- MVar.newEmptyMVar
            release <- MVar.newEmptyMVar
            firstWorker <- Async.async $ StorageEffect.runImmediate do
              liftIO (runInIO (MVar.putMVar firstStarted () >> MVar.takeMVar release))
            MVar.takeMVar firstStarted
            secondWorker <- Async.async $ StorageEffect.runImmediate do
              liftIO (runInIO (MVar.putMVar secondStarted ()))
            startedWhileLocked <- isJust <$> timeout 100_000 (MVar.takeMVar secondStarted)
            liftIO $ assertBool "second writer must wait for the first transaction" (not startedWhileLocked)
            MVar.putMVar release ()
            startedAfterRelease <- isJust <$> timeout 1_000_000 (MVar.takeMVar secondStarted)
            liftIO $ assertBool "second writer should continue after commit" startedAfterRelease
            Async.wait firstWorker
            Async.wait secondWorker

testThreadStatsAccumulateRepliedBranch :: IO ()
testThreadStatsAccumulateRepliedBranch = do
  answers <- IORef.newIORef []
  replies <- IORef.newIORef []
  runAgentWith answers (ChatMock (Just replies) (Just "stats-reply") Nothing) do
    threads <- newThreadStore
    let key = threadMessageKey askHandlerMessage
        user1 = key "user-1"
        answer1 = key "answer-1"
        user2 = key "user-2"
        answer2 = key "answer-2"
        transcript1 = appendAssistant "A1" (startWithUser "U1")
        transcript2 = appendAssistant "A2" (appendUser "U2" transcript1)
        resource = Concurrency.Handle (Concurrency.Id 1)
    active1 <- fromMaybe (error "expected first active thread") <$>
      rememberActiveThread threads "run-1" Nothing (Just user1) askHandlerMessage "U1" resource (startWithUser "U1")
    addActiveThreadMessage threads active1 answer1
    finishActiveThread threads active1 transcript1
    active2 <- fromMaybe (error "expected second active thread") <$>
      rememberActiveThread threads "run-2" (Just answer1) (Just user2) askHandlerMessage "U2" resource transcript1
    addActiveThreadMessage threads active2 answer2
    finishActiveThread threads active2 transcript2
    persistStatsRun "run-1" "context_compaction" answer1 Nothing (LLM.TokenUsage 100 10 110 (Just 40))
    persistStatsRun "run-2" "recursive_transcript" answer2 (Just answer1.messageId) (LLM.TokenUsage 200 20 220 (Just 120))
    void $ AgentAuditStorage.persistEvent (addUTCTime 4 staleAuditTime) AgentAudit.SubAgentRunStarted
      { runId = "run-2"
      , childRunId = "child-run-1"
      , subagentId = "researcher"
      }
    persistChildStatsRun "child-run-1" (LLM.TokenUsage 80 10 90 (Just 20))
    void $ AgentAuditStorage.persistEvent (addUTCTime 9 staleAuditTime) AgentAudit.SubAgentRunStarted
      { runId = "child-run-1"
      , childRunId = "child-run-2"
      , subagentId = "reviewer"
      }
    persistChildStatsRun "child-run-2" (LLM.TokenUsage 60 5 65 (Just 30))
    void $ AgentAuditStorage.persistEvent (addUTCTime 10 staleAuditTime) AgentAudit.SubAgentRunStarted
      { runId = "run-2"
      , childRunId = "child-run-3"
      , subagentId = "researcher"
      }
    persistChildStatsRun "child-run-3" (LLM.TokenUsage 40 4 44 (Just 10))
    void $ AgentAuditStorage.persistEvent (addUTCTime 11 staleAuditTime) AgentAudit.SubAgentRunStarted
      { runId = "child-run-3"
      , childRunId = "child-run-4"
      , subagentId = "reviewer"
      }
    persistChildStatsRun "child-run-4" (LLM.TokenUsage 30 3 33 (Just 5))
    void $ AgentAuditStorage.persistEvent (addUTCTime 12 staleAuditTime) AgentAudit.AgentThreadLinked
      { runId = "run-2"
      , linkedMessageId = answer2.messageId
      , linkedMessageKey = Just answer2
      , parentMessageId = Just answer1.messageId
      }
    let createResource runId resourceId =
          ResourceEffect.createNamedForRun @SubAgentResource.SubAgent runId Nothing resourceId ResourceEffect.Init
            { message = askHandlerMessage
            , arguments = SubAgentResource.SubAgentArgs
                { systemContext = ""
                , toolNames = []
                , ttlMinutes = 5
                }
            }
    void (createResource "run-1" "first-resource")
    void (createResource "run-2" "second-resource")
    void (createResource "unrelated-run" "unrelated-resource")
    runHandlers (auditHandlers threads) (statsMessage "stats-1" answer1.messageId)
    runHandlers (auditHandlers threads) (statsMessage "stats-2" answer2.messageId)
  IORef.readIORef replies >>= \case
    [firstStats, secondStats] -> do
      assertBool [i|first answer stats should include one run; got #{firstStats}|] ("- runs: 1" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should include lifecycle timing; got #{firstStats}|] ("- run wall time: 3.0s total (includes model and tools)" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should include model timing; got #{firstStats}|] ("- model time: 1.0s completed" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should include context messages; got #{firstStats}|] ("- context messages: 2 now / 2 peak" `Text.isInfixOf` firstStats)
      assertBool [i|compaction stats should hide recursive transcript flushes; got #{firstStats}|]
        ("- context compactions: 1 calls, tokens unreported" `Text.isInfixOf` firstStats && not ("recursive transcript flushes" `Text.isInfixOf` firstStats))
      assertBool [i|first answer stats should include run config; got #{firstStats}|] ("- run config: 8 max tool turns, 2 exposed tools" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should include only first-run tokens; got #{firstStats}|] ("- tokens: 110 total (100 prompt, 10 completion;" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should include only its resource; got #{firstStats}|] ("- resources: 1" `Text.isInfixOf` firstStats && "`first-resource` (`SubAgent`): ready" `Text.isInfixOf` firstStats)
      assertBool [i|first answer stats should exclude later resources; got #{firstStats}|] (not ("`second-resource`" `Text.isInfixOf` firstStats))
      assertBool [i|second answer stats should include both runs; got #{secondStats}|] ("- runs: 2" `Text.isInfixOf` secondStats)
      assertBool [i|second answer stats should sum the replied branch; got #{secondStats}|] ("- tokens: 330 total (300 prompt, 30 completion; request cache: 160 hit, 53.3%)" `Text.isInfixOf` secondStats)
      assertBool [i|second answer stats should sum the latest agent run; got #{secondStats}|] ("- current run: 220 total (200 prompt, 20 completion; request cache: 120 hit, 60.0%)" `Text.isInfixOf` secondStats)
      assertBool [i|second answer stats should count both model turns; got #{secondStats}|] ("- model turns: 2" `Text.isInfixOf` secondStats)
      let rootStats = fst (Text.breakOn "- subagents:" secondStats)
      assertBool [i|recursive transcript stats should hide compaction summary; got #{rootStats}|]
        ("- recursive transcript flushes: 2" `Text.isInfixOf` rootStats && not ("context compactions" `Text.isInfixOf` rootStats))
      assertBool [i|second answer stats should show enabled tool groups above tool calls; got #{secondStats}|]
        ("- tool enabled: essential (8), work (2)\n- tool calls:" `Text.isInfixOf` secondStats)
      assertBool [i|second answer stats should merge each subagent's runs; got #{secondStats}|] $
        all (`Text.isInfixOf` secondStats)
          [ "- subagents: 2 agents"
          , "`researcher` (`child-run-3`, 2 runs): finished:answered, 2 model turns"
          , "    - subagents: 1 agent"
          , "`reviewer` (`child-run-4`, 2 runs): finished:answered, 2 model turns"
          , "- tokens: 134 total (120 prompt, 14 completion;"
          , "- tokens: 98 total (90 prompt, 8 completion;"
          ]
          && all (not . (`Text.isInfixOf` secondStats)) ["child-run-1", "child-run-2"]
          && Text.count "`researcher` (" secondStats == 1
          && Text.count "`reviewer` (" secondStats == 1
      assertBool [i|second answer stats should include branch resources; got #{secondStats}|] ("- resources: 2" `Text.isInfixOf` secondStats && all (`Text.isInfixOf` secondStats) ["`first-resource`", "`second-resource`"])
      assertBool [i|thread stats should exclude unrelated resources; got #{secondStats}|] (not ("`unrelated-resource`" `Text.isInfixOf` secondStats))
    other ->
      assertFailure [i|expected two thread stats replies, got #{length other}|]

testThreadStatsShowActiveRunningTools :: IO ()
testThreadStatsShowActiveRunningTools = do
  answers <- IORef.newIORef []
  replies <- IORef.newIORef []
  runAgentWith answers (ChatMock (Just replies) (Just "stats-reply") Nothing) do
    threads <- newThreadStore
    let key = threadMessageKey askHandlerMessage
        original = key "user-1"
        assistant = key "assistant-1"
        toolMessage = key "tool-message-1"
        steer =
          askHandlerMessage
            { messageId = Just "user-2"
            , replyToMessageId = Just assistant.messageId
            , text = "steer"
            }
        resource = Concurrency.Handle (Concurrency.Id 1)
        transcript = startWithUser "U1"
    active <- fromMaybe (error "expected active thread") <$>
      rememberActiveThread threads "active-run" Nothing (Just original) askHandlerMessage "U1" resource transcript
    addActiveThreadMessage threads active assistant
    addActiveThreadMessage threads active toolMessage
    void $ enqueueActiveThreadSteer threads steer (inputWithImages steer.text [])
    now <- liftIO getCurrentTime
    void $ AgentAuditStorage.persistEvent now AgentAudit.AgentRunStarted
      { runId = "active-run"
      , messageId = Just original.messageId
      , maxTurns = 8
      , exposedTools = ["run_bash"]
      , contextStrategy = Just "context_compaction"
      }
    void $ AgentAuditStorage.persistEvent now AgentAudit.ModelTurnStarted
      { runId = "active-run"
      , turn = 1
      , messageCount = 2
      , exposedTools = ["run_bash"]
      , toolGroups = Just [("essential", 8)]
      }
    void $ AgentAuditStorage.persistEvent now AgentAudit.ModelTurnFinished
      { runId = "active-run"
      , turn = 1
      , answerKind = "tool_request"
      , contentLength = 0
      , toolCalls = []
      , tokenUsage = Just (LLM.TokenUsage 100 10 110 (Just 40))
      }
    void $ AgentAuditStorage.persistEvent now AgentAudit.ModelTurnStarted
      { runId = "active-run"
      , turn = 2
      , messageCount = 4
      , exposedTools = ["run_bash"]
      , toolGroups = Just [("essential", 8), ("work", 1)]
      }
    void $ AgentAuditStorage.persistEvent now AgentAudit.ModelTurnFinished
      { runId = "active-run"
      , turn = 2
      , answerKind = "tool_request"
      , contentLength = 0
      , toolCalls = [AgentAudit.ToolCallTrace "call-1" "run_bash" "{}"]
      , tokenUsage = Just (LLM.TokenUsage 300 30 330 (Just 200))
      }
    void $ AgentAuditStorage.persistEvent now AgentAudit.ToolCallStarted
      { runId = "active-run"
      , turn = 2
      , toolCall = AgentAudit.ToolCallTrace "call-1" "run_bash" "{}"
      }
    let staleTime = addUTCTime (-10) now
    void $ AgentAuditStorage.persistEvent staleTime AgentAudit.AgentRunStarted
      { runId = "stale-run"
      , messageId = Just original.messageId
      , maxTurns = 8
      , exposedTools = ["fetch_url"]
      , contextStrategy = Just "context_compaction"
      }
    void $ AgentAuditStorage.persistEvent staleTime AgentAudit.ToolCallStarted
      { runId = "stale-run"
      , turn = 1
      , toolCall = AgentAudit.ToolCallTrace "stale-call" "fetch_url" "{}"
      }
    void $ AgentAuditStorage.persistEvent staleTime AgentAudit.AgentRunFinished
      { runId = "stale-run"
      , status = "answered"
      , finalLength = 0
      , turnsUsed = 1
      }
    void $ AgentAuditStorage.persistEvent staleTime AgentAudit.AgentThreadLinked
      { runId = "stale-run"
      , linkedMessageId = original.messageId
      , linkedMessageKey = Just original
      , parentMessageId = Nothing
      }
    for_ ["user-1", "assistant-1", "tool-message-1", "user-2"] \messageId ->
      runHandlers (auditHandlers threads) (statsMessage (textMessageId ("stats-" <> messageIdText messageId)) messageId)
    runHandlers (auditHandlers threads)
      (commandMessage "!audit" "audit-current" original.messageId)
    runHandlers (auditHandlers threads)
      (commandMessage "!audit all" "audit-all" original.messageId)
    finishActiveThread threads active transcript
  allReplies <- IORef.readIORef replies
  let (statsReplies, auditReplies) = splitAt 4 allReplies
  length statsReplies @?= 4
  for_ statsReplies \reply -> do
    assertBool "every active alias should report active status" ("- status: active" `Text.isInfixOf` reply)
    assertBool "active stats should include every current-run model turn" ("- model turns: 2" `Text.isInfixOf` reply)
    assertBool "active stats should sum every model request in the replied branch" ("- tokens: 440 total (400 prompt, 40 completion; request cache: 240 hit, 60.0%)" `Text.isInfixOf` reply)
    assertBool "active stats should sum every model request in the current agent run" ("- current run: 440 total (400 prompt, 40 completion; request cache: 240 hit, 60.0%)" `Text.isInfixOf` reply)
    assertBool "active stats should expose current run phase and steer queue" ("- current run: `active-run` (phase: tools, 1 pending steers)" `Text.isInfixOf` reply)
    assertBool "active stats should expose context message growth" ("- context messages: 4 now / 4 peak" `Text.isInfixOf` reply)
    assertBool "active stats should expose enabled tool groups above tool calls"
      ("- tool enabled: essential (8), work (1)\n- tool calls:" `Text.isInfixOf` reply)
    assertBool "active stats should separate stale historical tools" ("- tool calls: 2 (0 ok, 0 failed, 0 interrupted, 1 running, 1 stale/unreported)" `Text.isInfixOf` reply)
    assertBool "active stats should name the running tool" ("`run_bash`" `Text.isInfixOf` reply)
    assertBool "active stats should not list a stale tool as running" (not ("`fetch_url` (`id=" `Text.isInfixOf` reply))
  case auditReplies of
    [currentAudit, allAudit] -> do
      assertBool "current audit should include the active turn" ("tool=run_bash" `Text.isInfixOf` currentAudit)
      assertBool "current audit should exclude preceding turns" (not ("tool=fetch_url" `Text.isInfixOf` currentAudit))
      assertBool "all audit should include the active turn" ("tool=run_bash" `Text.isInfixOf` allAudit)
      assertBool "all audit should include preceding turns" ("tool=fetch_url" `Text.isInfixOf` allAudit)
    other ->
      assertFailure [i|expected current and all audit replies, got #{length other}|]

persistStatsRun
  :: (StorageEffect.Storage :> es, KatipE :> es, IOE :> es)
  => Text
  -> Text
  -> ThreadMessageKey
  -> Maybe MessageId
  -> LLM.TokenUsage
  -> Eff es ()
persistStatsRun runId contextStrategy linkedKey parentMessageId tokenUsage = do
  void $ AgentAuditStorage.persistEvent staleAuditTime AgentAudit.AgentRunStarted
    { runId
    , messageId = Just linkedKey.messageId
    , maxTurns = 8
    , exposedTools = ["sandbox", "subagent"]
    , contextStrategy = Just contextStrategy
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 1 staleAuditTime) AgentAudit.ModelTurnStarted
    { runId
    , turn = 1
    , messageCount = 2
    , exposedTools = ["sandbox", "subagent"]
    , toolGroups = Just [("essential", 8), ("work", 2)]
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 2 staleAuditTime) AgentAudit.ModelTurnFinished
    { runId
    , turn = 1
    , answerKind = "final"
    , contentLength = 2
    , toolCalls = []
      , tokenUsage = Just tokenUsage
      }
  case contextStrategy of
    "context_compaction" ->
      void $ AgentAuditStorage.persistEvent (addUTCTime 2 staleAuditTime) AgentAudit.ContextCompacted
        { runId
        , turn = 1
        , messageCount = 2
        , tokenUsage = Nothing
        }
    "recursive_transcript" ->
      replicateM_ 2 $ void $ AgentAuditStorage.persistEvent (addUTCTime 2 staleAuditTime) AgentAudit.RecursiveTranscriptFlushed
        { runId
        , turn = 1
        }
    _ -> pure ()
  void $ AgentAuditStorage.persistEvent (addUTCTime 3 staleAuditTime) AgentAudit.AgentRunFinished
    { runId
    , status = "answered"
    , finalLength = 2
    , turnsUsed = 1
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 3 staleAuditTime) AgentAudit.AgentThreadLinked
    { runId
    , linkedMessageId = linkedKey.messageId
    , linkedMessageKey = Just linkedKey
    , parentMessageId
    }

persistChildStatsRun
  :: (StorageEffect.Storage :> es, KatipE :> es, IOE :> es)
  => Text
  -> LLM.TokenUsage
  -> Eff es ()
persistChildStatsRun runId tokenUsage = do
  void $ AgentAuditStorage.persistEvent (addUTCTime 5 staleAuditTime) AgentAudit.AgentRunStarted
    { runId
    , messageId = Nothing
    , maxTurns = 8
    , exposedTools = ["sandbox"]
    , contextStrategy = Just "context_compaction"
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 6 staleAuditTime) AgentAudit.ModelTurnStarted
    { runId
    , turn = 1
    , messageCount = 1
    , exposedTools = ["sandbox"]
    , toolGroups = Just [("essential", 8), ("sandbox", 7)]
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 7 staleAuditTime) AgentAudit.ModelTurnFinished
    { runId
    , turn = 1
    , answerKind = "final"
    , contentLength = 4
    , toolCalls = []
    , tokenUsage = Just tokenUsage
    }
  void $ AgentAuditStorage.persistEvent (addUTCTime 8 staleAuditTime) AgentAudit.AgentRunFinished
    { runId
    , status = "answered"
    , finalLength = 4
    , turnsUsed = 1
    }

statsMessage :: MessageId -> MessageId -> IncomingMessage
statsMessage =
  commandMessage "!stats"

commandMessage :: Text -> MessageId -> MessageId -> IncomingMessage
commandMessage commandText messageId parentId =
  askHandlerMessage
    { messageId = Just messageId
    , replyToMessageId = Just parentId
    , text = commandText
    }

testThreadAuditScope :: IO ()
testThreadAuditScope = do
  (firstRecords, secondRecords, otherPlatformRecords) <- runEff $
    runConcurrent $
      runPrim $
        runTestLog $
          StorageSQLite.runStorageSQLitePath ":memory:" do
            AgentAuditStorage.ensureAgentAuditTable
            let firstKey = ThreadMessageKey PlatformQQ (Just "1") "same-message"
                secondKey = ThreadMessageKey PlatformQQ (Just "2") "same-message"
                otherPlatformKey = ThreadMessageKey PlatformTelegram (Just "1") "same-message"
            persistAuditOccurrence firstKey "first"
            persistAuditOccurrence secondKey "second"
            persistAuditOccurrence otherPlatformKey "other-platform"
            (,,)
              <$> AgentAuditStorage.queryStoredThreadAudit firstKey
              <*> AgentAuditStorage.queryStoredThreadAudit secondKey
              <*> AgentAuditStorage.queryStoredThreadAudit otherPlatformKey
  auditToolNames firstRecords @?= ["first"]
  auditToolNames secondRecords @?= ["second"]
  auditToolNames otherPlatformRecords @?= ["other-platform"]
  where
    persistAuditOccurrence linkedKey toolName = do
      void $ AgentAuditStorage.persistEvent staleAuditTime AgentAudit.ToolCallStarted
        { runId = "agent-reused"
        , turn = 1
        , toolCall = AgentAudit.ToolCallTrace{id = "call", name = toolName, arguments = "{}"}
        }
      void $ AgentAuditStorage.persistEvent staleAuditTime AgentAudit.AgentThreadLinked
        { runId = "agent-reused"
        , linkedMessageId = linkedKey.messageId
        , linkedMessageKey = Just linkedKey
        , parentMessageId = Nothing
        }

    auditToolNames records =
      [ auditCall.name
      | AgentAudit.AgentAuditRecord{event = AgentAudit.ToolCallStarted{toolCall = auditCall}} <- records
      ]

testAgentAuditRecentRecordsExcludeSyntheticRestartedRuns :: IO ()
testAgentAuditRecentRecordsExcludeSyntheticRestartedRuns = do
  (records, toolUses) <- runEff $
    runConcurrent $
      runPrim $
        runTestLog $
          StorageSQLite.runStorageSQLitePath ":memory:" do
            AgentAuditStorage.ensureAgentAuditTable
            void $ AgentAuditStorage.persistEvent staleAuditTime AgentAudit.ToolCallStarted
              { runId = "run-stale"
              , turn = 1
              , toolCall = AgentAudit.ToolCallTrace
                  { id = "call-stale"
                  , name = "fetch_url"
                  , arguments = "{}"
                  }
              }
            AgentAudit.runAgentAudit do
              (,) <$> AgentAudit.queryRecentAuditRecords 10 <*> AgentAudit.queryRecentToolUses 10
  case records of
    [record] ->
      assertBool "recent raw audit records should keep persisted ids" (record.id > 0)
    _ ->
      assertFailure [i|expected one persisted audit record, got #{length records}|]
  case toolUses of
    [toolUse] ->
      case toolUse.status of
        AgentAudit.ToolUseInterrupted{reason} ->
          reason @?= "restarted"
        other ->
          assertFailure ("expected restarted stale tool use, got " <> show other)
    _ ->
      assertFailure [i|expected one projected tool use, got #{length toolUses}|]

staleAuditTime :: UTCTime
staleAuditTime =
  UTCTime (fromGregorian 2020 1 1) 0

testAgentAuditStorageOmitsLargeToolResults :: IO ()
testAgentAuditStorageOmitsLargeToolResults =
  withSQLiteTempPath "audit-large-tool-result" \dbPath ->
    withTempDir "audit-large-tool-result-media" \dir -> do
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          toolResultText = "{\"items\":[" <> Text.intercalate "," (replicate 5000 "\"value\"") <> "]}"
          resultBytes = TextEncoding.encodeUtf8 toolResultText
      answers <- IORef.newIORef
        [ chatAnswer "" [toolCall "call-1" "large_audit_result" (Aeson.object [])]
        , chatAnswer "done" []
        ]
      let runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runPrim
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . ConcurrencyManager.runConcurrencyManager
              . EffectfulResource.runResource
              . ResourceManager.runResourceManager
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
              . LLMTest.runLLMWith
                  (\_ -> S.yield "unused text stream answer" $> "unused text stream answer")
                  (\_ _ -> S.yield "unused image answer" $> "unused image answer")
                  (\_ _ _ _ -> S.yield "unused image edit answer" $> "unused image edit answer")
                  (\_ _ -> S.yield "unused audio answer" $> "unused audio answer")
                  (\_ _ -> do
                      answer <- liftIO (popAnswer answers)
                      case answer of
                        LLM.ChatFinalAnswer{content} ->
                          S.yield content
                        LLM.ChatToolRequest{content}
                          | Text.null content -> pure ()
                          | otherwise -> S.yield content
                      pure answer)
              . AgentAudit.runAgentAudit
              . Chat.runChatWith NoopChatDriver
      runResult <- runEff $ runStack do
        agentRun <- startTestRuntime 4 agentContext [largeAuditResultTool toolResultText]
        timings <- ToolTiming.newToolTimings
        let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
        void $ S.toList (Agent.agentStream program (startWithUser "audit large result"))
        uses <- AgentAudit.queryRecentToolUses 10
        mediaEntries <- Media.listMediaEntries 10
        pure (uses, mediaEntries)
      (toolUses, entries) <- either assertFailure pure runResult
      case toolUses of
        [toolUse] -> do
          case toolUse.result of
            Just stored -> do
              assertBool "large audit result is replaced by omitted marker" ("[tool result omitted;" `Text.isPrefixOf` stored)
              assertBool "audit marker keeps inferred JSON MIME" ("mime=application/json" `Text.isInfixOf` stored)
              assertBool "audit marker points to media cache" ("media_id=mf_" `Text.isInfixOf` stored)
              assertBool "audit marker keeps a preview" ("preview=\"{\\\"items\\\"" `Text.isInfixOf` stored)
              assertBool "audit row should not retain the full result tail" (not ("\"value\"]}" `Text.isInfixOf` stored))
            Nothing ->
              assertFailure "expected stored audit result"
          case toolUse.status of
            AgentAudit.ToolUseFinished{} ->
              pure ()
            other ->
              assertFailure ("expected finished tool use, got " <> show other)
        _ ->
          assertFailure [i|expected one tool use, got #{length toolUses}|]
      case entries of
        [Media.MediaCacheEntry{file, sourceKinds}] -> do
          file.mimeType @?= "application/json"
          file.size @?= StrictByteString.length resultBytes
          sourceKinds @?= [Media.ToolResultSource]
        other ->
          assertFailure [i|expected one cached result file, got #{length other}|]

largeAuditResultTool :: Text -> BotTool (Eff es)
largeAuditResultTool result =
  AgentTool.withDescription "fake large audit result"
  $ AgentTool.tool "large_audit_result" AgentTool.noArguments
      (pure (Agent.toolText result))

testAgentOmitsLargeToolResultAfterOneModelTurnConsumesIt :: IO ()
testAgentOmitsLargeToolResultAfterOneModelTurnConsumesIt = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "large_result" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  let largeResult = "large-result:" <> Text.replicate 5000 "x"
      oneShotLargeResultTool =
        AgentTool.withDescription "return a large result"
        $ AgentTool.tool "large_result" AgentTool.noArguments
            (pure (Agent.toolText largeResult))
  (_, transcript) <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 agentContext [oneShotLargeResultTool] (startWithUser "run it")
  requests <- IORef.readIORef captured
  case requests of
    [_firstRequest, secondRequest] -> do
      let encoded = jsonText secondRequest
      assertBool "current model turn keeps full large tool result" (largeResult `Text.isInfixOf` encoded)
      assertBool "current model turn is not replaced by persistence marker" (not ("[tool result omitted;" `Text.isInfixOf` encoded))
    other ->
      assertFailure [i|expected two LLM requests, got #{length other}|]
  continuationAnswers <- IORef.newIORef [chatAnswer "continued" []]
  _ <- runAgentCapturingMessages captured continuationAnswers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 1 agentContext [] transcript
  continuedRequests <- IORef.readIORef captured
  case drop 2 continuedRequests of
    [continuedRequest] -> do
      let encoded = jsonText continuedRequest
      assertBool "later model turn sees omitted tool result" ("[tool result omitted;" `Text.isInfixOf` encoded)
      assertBool "later model turn does not keep full large tool result" (not (largeResult `Text.isInfixOf` encoded))
    other ->
      assertFailure [i|expected one continuation LLM request, got #{length other}|]

testAgentStreamWithoutTiming :: IO ()
testAgentStreamWithoutTiming = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "untimed" "plain" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  transcript <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    let plain = AgentTool.tool "plain" AgentTool.noArguments (pure (Agent.toolText "raw result"))
    runtime <- startTestRuntime 3 agentContext [plain]
    _ S.:> result <- S.toList (Agent.agentStream runtime (startWithUser "no middleware"))
    pure result.transcript
  toolOutputs transcript @?= ["raw result"]

testToolTiming :: IO ()
testToolTiming = do
  answers <- IORef.newIORef []
  runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    now <- liftIO $ IORef.newIORef (0 :: Word64)
    saved <- liftIO $ IORef.newIORef (startWithUser "unsaved")
    base <- startTestRuntime 4 agentContext []
    timings <- ToolTiming.newToolTimings
    let runtime@AgentCore.Runtime{aroundToolTurn = timedTurn} = ToolTiming.withToolTiming (liftIO $ IORef.readIORef now) timings
          (withTranscriptSnapshots (liftIO . IORef.writeIORef saved) base)
    startedA <- MVar.newEmptyMVar
    startedB <- MVar.newEmptyMVar
    finishA <- MVar.newEmptyMVar
    finishB <- MVar.newEmptyMVar
    let a = toolCall "a" "fast" (Aeson.object [])
        b = toolCall "b" "slow" (Aeson.object [])
        request calls = AgentCore.ToolRequest
          { agentState = CoreRuntime.initialState (startWithUser "timing")
          , answered = startWithUser "timing"
          , toolContent = ""
          , toolCalls = calls
          }
        failure = AgentTypes.permanentArgumentFailure "invalid" "details"
    fast <- Async.async $ runtime.aroundToolCall 1 a HList.HNil do
      MVar.putMVar startedA ()
      MVar.takeMVar finishA
      pure (AgentTypes.toolTextWithImages "fast result" ["image"])
    slow <- Async.async $ runtime.aroundControlCall 1 b HList.HNil do
      MVar.putMVar startedB ()
      MVar.takeMVar finishB
      pure (AgentTypes.toolFailure failure)
    MVar.takeMVar startedA
    MVar.takeMVar startedB
    liftIO $ IORef.writeIORef now 20_000_000
    MVar.putMVar finishA ()
    resultA <- Async.wait fast
    liftIO $ IORef.writeIORef now 80_000_000
    MVar.putMVar finishB ()
    resultB <- Async.wait slow
    (finishedState, _) <- finishToolTurn timedTurn (request (a :| [b])) (pure (resultA :| [resultB]))
    liftIO do
      snapshot <- IORef.readIORef saved
      toolOutputs snapshot @?= toolOutputs finishedState.transcript
      AgentTypes.toolResultContent resultA @?= "fast result"
      AgentTypes.toolResultImageUrls resultA @?= ["image"]
      fmap (.category) (AgentTypes.toolResultFailure resultB) @?= Just failure.category
      AgentTypes.toolResultContent resultB @?= "invalid"
      toolOutputs finishedState.transcript @?=
        [ "fast result\n[tool_call.elapsed_time: 0.020s]"
        , "invalid\n[tool_call.elapsed_time: 0.080s]"
        ]
    cancelled <- Async.async $ runtime.aroundToolCall 1 a HList.HNil do
      MVar.putMVar startedA ()
      MVar.takeMVar finishA
      pure (Agent.toolText "unreachable")
    MVar.takeMVar startedA
    Async.cancel cancelled
    outcome <- Async.waitCatch cancelled
    liftIO $ assertBool "cancellation propagates" (isLeft outcome)
    (cancelState, _) <- finishToolTurn timedTurn (request (a :| [])) (pure (Agent.toolText "placeholder" :| []))
    liftIO $ toolOutputs cancelState.transcript @?= ["placeholder"]

testToolTimingCompaction :: IO ()
testToolTimingCompaction = runEff . Media.runMediaPassthrough $ do
  let suffix = "\n[tool_call.elapsed_time: 1.237s]"
  liftIO $ for_ [(0, "0.000"), (999_999, "0.000"), (1_000_000, "0.001"), (999_999_999, "0.999"), (1_000_000_000, "1.000"), (maxBound, "18446744073.709")] \(ns, seconds) ->
    ToolResultCompaction.withToolElapsedTime ns "" @?= "\n[tool_call.elapsed_time: " <> seconds <> "s]"
  for_ [(limit, character) | limit <- [4096, 10000], character <- ["x", "\n", "\NUL", "界"]] \(limit, character) ->
    for_ [limit - Text.length suffix - 1, limit - Text.length suffix, limit - Text.length suffix + 1, limit - 1, limit, limit + 1] \size -> do
      let body = Text.replicate size character
          timed = ToolResultCompaction.withToolElapsedTime 1_237_999_999 body
      compacted <- ToolResultCompaction.compactToolResultText limit timed
      again <- ToolResultCompaction.compactToolResultText limit compacted
      liftIO do
        timed @?= body <> suffix
        assertBool "annotation survives" (suffix `Text.isSuffixOf` compacted)
        Text.count "[tool_call.elapsed_time:" compacted @?= 1
        assertBool "whole result fits the view limit" (Text.length compacted <= limit)
        assertBool "compacts exactly above the whole-message boundary" $
          ("[tool result omitted;" `Text.isPrefixOf` compacted) == (size + Text.length suffix > limit)
        again @?= compacted

testAgentHardLimitsImmediateToolResults :: IO ()
testAgentHardLimitsImmediateToolResults = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "huge_result" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  let hugeResult = "huge-result:" <> Text.replicate 10001 "x"
      hugeResultTool =
        AgentTool.withDescription "return a huge result"
        $ AgentTool.tool "huge_result" AgentTool.noArguments
            (pure (Agent.toolText hugeResult))
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 agentContext [hugeResultTool] (startWithUser "run it")
  requests <- IORef.readIORef captured
  case requests of
    [_firstRequest, secondRequest] -> do
      let encoded = jsonText secondRequest
      assertBool "immediate model input uses the omitted marker" ("[tool result omitted;" `Text.isInfixOf` encoded)
      assertBool "immediate model input excludes the huge result" (not (hugeResult `Text.isInfixOf` encoded))
    other ->
      assertFailure [i|expected two LLM requests, got #{length other}|]

testAgentAuditRecordsStructuredToolFailureCategory :: IO ()
testAgentAuditRecordsStructuredToolFailureCategory = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "run_bash" (Aeson.object ["script" Aeson..= ("echo nope" :: Text)])]
    , chatAnswer "done" []
    ]
  toolUses <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    agentRun <- startTestRuntime 4 agentContext AgentTools.defaultTools
    timings <- ToolTiming.newToolTimings
    let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
    _ <- S.mapM_ (\_ -> pure ()) (Agent.agentStream program (startWithUser "run command"))
    AgentAudit.queryRecentToolUses 10
  case toolUses of
    [toolUse] ->
      case toolUse.status of
        AgentAudit.ToolUseFinished{status} ->
          status @?= "permission_denied"
        other ->
          assertFailure ("expected finished tool use, got " <> show other)
    _ ->
      assertFailure [i|expected one tool use, got #{length toolUses}|]

testAskHandlerAnnouncesNoisyToolCallsWithAuditId :: IO ()
testAskHandlerAnnouncesNoisyToolCallsWithAuditId = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "image_generate" (Aeson.object ["prompt" Aeson..= ("cat" :: Text)])]
    , chatAnswer "done" []
    ]
  replies <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWith answers (ChatMock (Just replies) (Just "45") Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
  sent <- IORef.readIORef replies
  case sent of
    progress : _ ->
      assertBool
        [i|expected noisy tool progress message with audit id, got #{progress}|]
        ("正在调用 image_generate 工具...（id=" `Text.isPrefixOf` progress && "）" `Text.isSuffixOf` progress)
    _ ->
      assertFailure [i|expected noisy tool progress reply, got #{show sent :: String}|]

testAskHandlerFlushesStreamedContentBeforeToolCalls :: IO ()
testAskHandlerFlushesStreamedContentBeforeToolCalls = do
  answers <- IORef.newIORef
    [ StreamingAnswer
        { chunks = ["我会", "查天气"]
        , answer = chatAnswer "我会查天气" [toolCall "call-1" "get_weather" (Aeson.object ["location" Aeson..= ("Berlin" :: Text)])]
        }
    , StreamingAnswer
        { chunks = ["我已经查", "到天气"]
        , answer = chatAnswer "我已经查到天气" []
        }
    ]
  replies <- IORef.newIORef ([] :: [Text])
  _ <- runAgentWithStreamingAnswers answers (ChatMock (Just replies) (Just "46") Nothing) do
    threads <- newThreadStore
    runAskHandlersAndWait Agent.defaultToolConfig askHandlerConfig threads askHandlerMessage
  IORef.readIORef replies >>= (@?= ["我会查天气", "我已经查到天气"])

testAgentStreamsToolRequestContentBeforeToolNotification :: IO ()
testAgentStreamsToolRequestContentBeforeToolNotification = do
  answers <- IORef.newIORef
    [ chatAnswer "我先查看当前消息。" [toolCall "call-1" "message_info" (Aeson.object [])]
    , chatAnswer "done" []
    ]
  outputs S.:> result <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    S.toList (runTestAgentStreaming 4 agentContext AgentTools.defaultTools (startWithUser "inspect"))
  streamAnswerText outputs @?= "我先查看当前消息。done"
  case outputs of
    [Agent.ContentDelta progress, Agent.ToolCallNotification toolCalls, Agent.ContentDelta finalChunk] -> do
      progress @?= "我先查看当前消息。"
      map (.name) (toList toolCalls) @?= ["message_info"]
      finalChunk @?= "done"
      case find ((not . null) . (.toolCalls)) (transcriptMessagesList result) of
        Just LLM.ChatMessage{role, content = Just (LLM.TextContent content), toolCalls = savedToolCalls} -> do
          role @?= "assistant"
          content @?= "我先查看当前消息。"
          map (.name) savedToolCalls @?= ["message_info"]
        other ->
          assertFailure [i|expected assistant tool request snapshot, got #{show other :: String}|]
    other ->
      assertFailure [i|expected separated intermediate and final output, got #{showSeparatedOutputs other}|]

testChatAnswerJsonRemainsObjectCompatible :: IO ()
testChatAnswerJsonRemainsObjectCompatible = do
  let call = toolCall "call-1" "fetch_url" (Aeson.object ["url" Aeson..= ("https://example.test" :: Text)])
  Aeson.toJSON (chatAnswer "done" []) @?=
    Aeson.object
      [ "content" Aeson..= ("done" :: Text)
      , "toolCalls" Aeson..= ([] :: [LLM.ToolCall])
      ]
  Aeson.toJSON (chatAnswer "checking" [call]) @?=
    Aeson.object
      [ "content" Aeson..= ("checking" :: Text)
      , "toolCalls" Aeson..= [call]
      ]

testReplyBodyParsesStructuredContent :: IO ()
testReplyBodyParsesStructuredContent = do
  ReplyBody.replyContentFromBody
    (Text.unlines ["hello", "[image] https://example.test/a.png", "world", "  [image] file:///tmp/b.png  "])
    @?= ReplyBody.ReplyContent
      { text = "hello\nworld"
      , images = ["https://example.test/a.png", "file:///tmp/b.png"]
      }
  ReplyBody.replyContentToBody
    ReplyBody.ReplyContent
      { text = "hello"
      , images = ["https://example.test/a.png", "file:///tmp/b.png"]
      }
    @?= "hello\n[image] https://example.test/a.png\n[image] file:///tmp/b.png"
  ReplyBody.renderReplyBody "hello\n[image] https://example.test/a.png\nworld" @?= "hello\nworld"
  ReplyBody.replyImageUrls "hello\n[image] https://example.test/a.png\n[image] file:///tmp/b.png" @?=
    ["https://example.test/a.png", "file:///tmp/b.png"]

testLLMToolRequestContentStreamsImmediatelyWhenEnabled :: IO ()
testLLMToolRequestContentStreamsImmediatelyWhenEnabled = do
  let payloads =
        [ streamPayload (Aeson.object ["content" Aeson..= ("我先查看当前消息。" :: Text)])
        , streamPayload
            ( Aeson.object
                [ "tool_calls" Aeson..=
                    [ Aeson.object
                        [ "index" Aeson..= (0 :: Int)
                        , "id" Aeson..= ("call-1" :: Text)
                        , "function" Aeson..=
                            Aeson.object
                              [ "name" Aeson..= ("message_info" :: Text)
                              , "arguments" Aeson..= ("{}" :: Text)
                              ]
                        ]
                    ]
                ]
            )
        ]
  case LLMTransport.chatStreamTextFromPayloads True payloads of
    Right (outputs, LLM.ChatToolRequest{content, toolCalls}) -> do
      outputs @?= ["我先查看当前消息。"]
      content @?= "我先查看当前消息。"
      map (.name) (toList toolCalls) @?= ["message_info"]
    Right other ->
      assertFailure [i|expected tool request stream result, got #{show other :: String}|]
    Left err ->
      assertFailure (Text.unpack err)

testLLMStreamingResponsePreservesTokenUsage :: IO ()
testLLMStreamingResponsePreservesTokenUsage = do
  let usage = Aeson.object
        [ "prompt_tokens" Aeson..= (900 :: Int)
        , "completion_tokens" Aeson..= (200 :: Int)
        , "total_tokens" Aeson..= (1100 :: Int)
        , "prompt_tokens_details" Aeson..= Aeson.object
            ["cached_tokens" Aeson..= (600 :: Int)]
        ]
      payloads =
        [ streamPayload (Aeson.object ["content" Aeson..= ("done" :: Text)])
        , Aeson.object
            [ "choices" Aeson..= ([] :: [Aeson.Value])
            , "usage" Aeson..= usage
            ]
        ]
  case LLMTransport.chatStreamTextFromPayloads True payloads of
    Right (_outputs, answer) ->
      LLM.chatAnswerTokenUsage answer @?= Just highTokenUsage
    Left err ->
      assertFailure (Text.unpack err)

testLLMImageStreamRequestAsksOnlyForFinalImage :: IO ()
testLLMImageStreamRequestAsksOnlyForFinalImage =
  LLMTransport.imageGenerationStreamingRequestPayload imageStreamTestConfig LLM.defaultImageRequestOptions "gpt-image-2" "draw this"
    @?=
      Aeson.object
        [ "model" Aeson..= ("gpt-image-2" :: Text)
        , "prompt" Aeson..= ("draw this" :: Text)
        , "output_format" Aeson..= ("webp" :: Text)
        , "stream" Aeson..= True
        , "partial_images" Aeson..= (0 :: Int)
        ]

testLLMGifRequest :: IO ()
testLLMGifRequest = do
  let options = LLM.defaultImageRequestOptions
        { LLM.outputFormat = Just "gif"
        , LLM.frameCount = Just 12
        , LLM.frameDurationMs = Just 150
        }
      payload cfg opts = LLMTransport.imageGenerationStreamingRequestPayload cfg opts "gpt-image-2.6-sunburst" "loop"
      baseFields =
        [ "model" Aeson..= ("gpt-image-2.6-sunburst" :: Text)
        , "prompt" Aeson..= ("loop" :: Text)
        , "output_format" Aeson..= ("gif" :: Text)
        ]
  payload imageStreamTestConfig options @?= Aeson.object
    (baseFields <> ["frame_count" Aeson..= (12 :: Int), "frame_duration_ms" Aeson..= (150 :: Int)])
  let gifProvider = imageStreamTestConfig{LLMProvider.outputFormat = Just " GIF "}
  payload gifProvider LLM.defaultImageRequestOptions @?= Aeson.object baseFields
  payload gifProvider LLM.defaultImageRequestOptions{LLM.outputFormat = Just "png"} @?= Aeson.object
    [ "model" Aeson..= ("gpt-image-2.6-sunburst" :: Text)
    , "prompt" Aeson..= ("loop" :: Text)
    , "output_format" Aeson..= ("png" :: Text)
    , "stream" Aeson..= True
    , "partial_images" Aeson..= (0 :: Int)
    ]
  LLMTransport.imageGenerationStreamBytesFromPayloads
    [Aeson.object ["data" Aeson..= [Aeson.object ["b64_json" Aeson..= ("R0lGODlh" :: Text)]]]]
    @?= Right "GIF89a"

testLLMGifTransport :: IO ()
testLLMGifTransport =
  withSQLiteTempPath "gif-transport" \dbPath ->
    withTempDir "gif-transport-media" \dir ->
      HTTP.newManager HTTP.defaultManagerSettings >>= \manager -> do
      let provider = imageStreamTestConfig
            { LLMProvider.apiKey = Just "test-key"
            , LLMProvider.canGenerate = True
            , LLMProvider.model = "gpt-image-2.6-sunburst"
            }
          cfg = LLMConfig.defaultConfig{LLMProvider.imageProvider = Just provider}
          mediaCfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          options = LLM.defaultImageRequestOptions{LLM.outputFormat = Just "gif", LLM.frameCount = Just 2}
      requests <- IORef.newIORef ([] :: [HTTP.Request])
      let mockHTTP = interpret $ \_ -> \case
            HTTP.Manager -> pure manager
            HTTP.OpenResponse request -> liftIO do
              IORef.modifyIORef' requests (<> [request])
              chunks <- IORef.newIORef [LazyByteString.toStrict (Aeson.encode (Aeson.object ["data" Aeson..= [Aeson.object ["b64_json" Aeson..= ("R0lGODlh" :: Text)]]]))]
              pure HTTPInternal.Response
                { HTTPInternal.responseStatus = HTTPStatus.status200
                , HTTPInternal.responseVersion = HTTPVersion.http11
                , HTTPInternal.responseHeaders = [("Content-Type", "application/json")]
                , HTTPInternal.responseBody = IORef.atomicModifyIORef' chunks $ \case
                    [] -> ([], "")
                    chunk : rest -> (rest, chunk)
                , HTTPInternal.responseCookieJar = HTTP.createCookieJar []
                , HTTPInternal.responseClose' = HTTPInternal.ResponseClose (pure ())
                , HTTPInternal.responseOriginalRequest = request
                , HTTPInternal.responseEarlyHints = []
                }
            _ -> error "Unexpected HTTP operation"
      result <- runEff $
        runFileSystem . runProcess . runFail . runConcurrent . runTestLog
          . StorageSQLite.runStorageSQLitePath dbPath
          . EffectfulResource.runResource . mockHTTP . runTimeout
          . MediaInterpreter.runMedia mediaCfg . LLMInterpreter.runLLM cfg $ do
            answer <- LLM.askImageWithHistoryWithOptions options [LLM.userText "loop"]
            traverse Media.mediaFileInfoByRef (Chat.replyImageUrls answer)
      case result of
        Right [Just info] -> do
          info.mimeType @?= "image/gif"
          info.sourceName @?= Just "llm-image.gif"
          StrictByteString.readFile info.path >>= (@?= "GIF89a")
        other -> assertFailure ("expected cached GIF, got " <> show other)
      captured <- IORef.readIORef requests
      case captured of
        [request] -> do
          HTTP.path request @?= "/v1/images/generations"
          filter ((== "Accept") . fst) (HTTP.requestHeaders request) @?= [("Accept", "application/json")]
          case HTTP.requestBody request of
            HTTP.RequestBodyLBS body -> do
              let decoded = Aeson.eitherDecode body :: Either String Aeson.Value
              decoded @?= Right (Aeson.object
                [ "model" Aeson..= ("gpt-image-2.6-sunburst" :: Text)
                , "prompt" Aeson..= ("loop" :: Text)
                , "output_format" Aeson..= ("gif" :: Text)
                , "frame_count" Aeson..= (2 :: Int)
                ])
            _ -> assertFailure "expected JSON request body"
        _ -> assertFailure "expected exactly one generation request"

testLLMGifOptions :: IO ()
testLLMGifOptions = do
  let gif = LLM.defaultImageRequestOptions{LLM.outputFormat = Just "gif"}
  -- Exhaust the frame-count range and both sides; durations include nonmultiples of 10.
  for_ [0..66] $ \count ->
    for_ [19,20,21,1999,2000,2001] $ \duration -> do
      let options = gif{LLM.frameCount = Just count, LLM.frameDurationMs = Just duration}
      isRight (LLM.validateImageRequestOptions False options) @?=
        (count >= 2 && count <= 64 && duration >= 20 && duration <= 2000)
      assertBool "editing never accepts GIF" (isLeft (LLM.validateImageRequestOptions True options))
  LLM.validateImageRequestOptions False gif @?= Right ()
  for_ [Nothing, Just "png", Just "webp"] $ \format -> do
    let still = LLM.defaultImageRequestOptions{LLM.outputFormat = format}
    LLM.validateImageRequestOptions True still @?= Right ()
    assertBool "frame count requires GIF" (isLeft (LLM.validateImageRequestOptions False still{LLM.frameCount = Just 9}))
    assertBool "frame duration requires GIF" (isLeft (LLM.validateImageRequestOptions False still{LLM.frameDurationMs = Just 200}))

testLLMAudioSpeechRequestIncludesProviderOptions :: IO ()
testLLMAudioSpeechRequestIncludesProviderOptions =
  LLMTransport.audioSpeechRequestPayload audioSpeechTestConfig options "tts-model" "say this"
    @?=
      Aeson.object
        [ "model" Aeson..= ("tts-model" :: Text)
        , "input" Aeson..= ("say this" :: Text)
        , "voice" Aeson..= ("verse" :: Text)
        , "response_format" Aeson..= ("wav" :: Text)
        , "speed" Aeson..= (1.25 :: Double)
        , "instructions" Aeson..= ("speak warmly" :: Text)
        ]
  where
    options = LLM.AudioRequestOptions
      { LLM.voice = Just "verse"
      , LLM.responseFormat = Just "wav"
      , LLM.speed = Nothing
      , LLM.instructions = Nothing
      }

testLLMImageStreamCompletedEventYieldsFinalImage :: IO ()
testLLMImageStreamCompletedEventYieldsFinalImage =
  case LLMTransport.imageGenerationStreamBytesFromPayloads [completed] of
    Right bytes ->
      bytes @?= "final-image"
    Left err ->
      assertFailure (Text.unpack err)
  where
    completed =
      Aeson.object
        [ "type" Aeson..= ("image_generation.completed" :: Text)
        , "b64_json" Aeson..= ("ZmluYWwtaW1hZ2U=" :: Text)
        ]

testLLMImageEditStreamCompletedEventYieldsFinalImage :: IO ()
testLLMImageEditStreamCompletedEventYieldsFinalImage =
  case LLMTransport.imageGenerationStreamBytesFromPayloads [completed] of
    Right bytes ->
      bytes @?= "edited-image"
    Left err ->
      assertFailure (Text.unpack err)
  where
    completed =
      Aeson.object
        [ "type" Aeson..= ("image_edit.completed" :: Text)
        , "b64_json" Aeson..= ("ZWRpdGVkLWltYWdl" :: Text)
        ]

testLLMImageEditAcceptsNonStreamingResponse :: IO ()
testLLMImageEditAcceptsNonStreamingResponse =
  LLMTransport.imageGenerationStreamBytesFromPayloads
    [Aeson.object ["data" Aeson..= [Aeson.object ["b64_json" Aeson..= ("ZWRpdGVkLWltYWdl" :: Text)]]]]
    @?= Right "edited-image"

testLLMImageEditRejectsExpiredMediaRef :: IO ()
testLLMImageEditRejectsExpiredMediaRef = do
  result <- runEff $
    runFileSystem
      . runProcess
      . runFail
      . runConcurrent
      . runTestLog
      . HTTP.runHTTP
      . runTimeout
      . runMediaLeavingRefs
      . EffectfulResource.runResource
      . LLMInterpreter.runLLM LLMConfig.defaultConfig
      $ S.toList_ (LLM.askImageEditStreaming "edit it" ["media:mf_expired"] Nothing)
  case result of
    Left err ->
      err @?= "Image edit media reference has expired: media:mf_expired"
    Right output ->
      assertFailure [i|expected expired media reference failure, got #{show output :: String}|]

testLLMImageStreamIgnoresPartialEventWithoutFinalImage :: IO ()
testLLMImageStreamIgnoresPartialEventWithoutFinalImage =
  case LLMTransport.imageGenerationStreamBytesFromPayloads [partial] of
    Left err ->
      err @?= "Image generation response was empty: no image output."
    Right bytes ->
      assertFailure [i|expected empty stream error, got #{show bytes :: String}|]
  where
    partial =
      Aeson.object
        [ "type" Aeson..= ("image_generation.partial_image" :: Text)
        , "b64_json" Aeson..= ("cGFydGlhbC1pbWFnZQ==" :: Text)
        , "partial_image_index" Aeson..= (0 :: Int)
        ]

testLLMLogJsonTruncatesBase64ImagePayloads :: IO ()
testLLMLogJsonTruncatesBase64ImagePayloads = do
  let payload = Text.replicate 160 "A"
      imageRef = "data:image/png;base64," <> payload
      logged = Log.logJsonText [LLM.userWithImages "look" [imageRef]]
  assertBool "log JSON should not contain the full base64 payload" (not (payload `Text.isInfixOf` logged))
  assertBool "log JSON should keep a recognizable truncated data URL" (("data:image/png;base64," <> Text.replicate 96 "A" <> "...") `Text.isInfixOf` logged)

imageStreamTestConfig :: LLMConfig.ImageProviderConfig
imageStreamTestConfig =
  LLMConfig.defaultImageProviderConfig
    { ImageConfig.outputFormat = Just "webp"
    }

audioSpeechTestConfig :: LLMConfig.AudioProviderConfig
audioSpeechTestConfig =
  LLMConfig.defaultAudioProviderConfig
    { AudioConfig.speed = Just 1.25
    , AudioConfig.instructions = Just "speak warmly"
    }

testLLMStreamingEffectPreservesYieldedChunks :: IO ()
testLLMStreamingEffectPreservesYieldedChunks = do
  chunks S.:> answer <- runEff $
    LLMTest.runLLMWith
      (\_ -> S.each ["he", "llo"] $> "hello")
      (\_ _ -> S.yield "unused image answer" $> "unused image answer")
      (\_ _ _ _ -> S.yield "unused image edit answer" $> "unused image edit answer")
      (\_ _ -> S.yield "unused audio answer" $> "unused audio answer")
      (\_ _ -> S.each ["to", "ol"] $> chatAnswer "tool" []) do
        S.toList (LLM.askWithToolsStreaming [] [LLM.userText "hello"])
  chunks @?= ["to", "ol"]
  case answer of
    LLM.ChatFinalAnswer{content} ->
      content @?= "tool"
    other ->
      assertFailure [i|expected final streaming answer, got #{show other :: String}|]

testEmptyChatReplySendsZeroWidthSpace :: IO ()
testEmptyChatReplySendsZeroWidthSpace = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  _ <- runEff $ runPrim $
    Chat.runChatWith
      defaultAgentMockChatDriver{agentReply = recordReply replies nextReplyId} $
        Chat.replyTo testMessage ""
  IORef.readIORef replies >>= (@?= [(Just "300", "\x200B")])

testEmptyStreamingChunksAreIgnored :: IO ()
testEmptyStreamingChunksAreIgnored = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  edits <- IORef.newIORef ([] :: [(MessageId, Text)])
  updates <- IORef.newIORef ([] :: [Text])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  let stream chunks = runEff $ runPrim $
        Chat.runChatWith
          defaultAgentMockChatDriver
            { agentReply = recordReply replies nextReplyId
            , agentEditMessage = recordEdit edits
            , agentMessageOutPolicy = \_ -> pure (Chat.EditableMessage 2 100)
            } $
            S.mapM_
              (\update -> liftIO $ IORef.modifyIORef' updates (<> [update.answer]))
              (Chat.streamReplyTo testMessage (S.each chunks $> ()))
  _ <- stream [""]
  IORef.readIORef replies >>= (@?= [])
  IORef.readIORef updates >>= (@?= [])
  _ <- stream ["", "answer"]
  IORef.readIORef replies >>= (@?= [(Just "300", "answer")])
  IORef.readIORef edits >>= (@?= [])
  IORef.readIORef updates >>= (@?= ["answer", "answer"])

testChatStreamingChunksRepliesAndYieldsUpdates :: IO ()
testChatStreamingChunksRepliesAndYieldsUpdates = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  updates <- IORef.newIORef ([] :: [(Maybe MessageId, [MessageId], Text)])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  (lastReply, result) <- runEff $ runPrim $
    Chat.runChatWith
      defaultAgentMockChatDriver
        { agentReply = recordReply replies nextReplyId
        , agentMessageOutPolicy = \_ -> pure (Chat.ChunkedMessage 4)
        } $
        S.mapM_
          (\update -> liftIO $ IORef.modifyIORef' updates (<> [(update.responseId, rights update.sentMessageResults, update.answer)]))
          (Chat.streamReplyTo testMessage (S.each ["ab", "cd", "ef"] $> ("abcdef" :: Text)))
  let responseId = lastReply.responseId
  responseId @?= Just "1"
  result @?= "abcdef"
  IORef.readIORef replies >>= (@?= [(Just "300", "abcd"), (Just "1", "ef")])
  IORef.readIORef updates >>= (@?= [(Nothing, [], "ab"), (Just "1", ["1"], "abcd"), (Just "1", [], "abcdef"), (Just "1", ["2"], "abcdef")])

testEditableSegmentedRepliesOpenNewTail :: IO ()
testEditableSegmentedRepliesOpenNewTail = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  edits <- IORef.newIORef ([] :: [(MessageId, Text)])
  updates <- IORef.newIORef ([] :: [(Maybe MessageId, [MessageId], Text)])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  (lastReply, result) <- runEff $ runPrim $
    Chat.runChatWith
      defaultAgentMockChatDriver
        { agentReply = recordReply replies nextReplyId
        , agentEditMessage = recordEdit edits
        , agentMessageOutPolicy = \_ -> pure (Chat.EditableMessage 2 100)
        } $
        S.mapM_
          (\update -> liftIO $ IORef.modifyIORef' updates (<> [(update.responseId, rights update.sentMessageResults, update.answer)]))
          ( Chat.streamMultipleRepliesTo
              testMessage
              (S.breaks Text.null (S.each ["ab", "", "cd", "ef"] $> ("cdef" :: Text)))
          )
  let responseId = lastReply.responseId
  responseId @?= Just "2"
  result @?= "cdef"
  IORef.readIORef replies >>= (@?= [(Just "300", "ab"), (Just "300", "cd")])
  IORef.readIORef edits >>= (@?= [("2", "cdef")])
  IORef.readIORef updates >>= (@?= [(Just "1", ["1"], "ab"), (Just "1", [], "ab"), (Just "2", ["2"], "cd"), (Just "2", [], "cdef"), (Just "2", [], "cdef")])

testSegmentedRepliesFlushFinalOpenSegment :: IO ()
testSegmentedRepliesFlushFinalOpenSegment = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  updates <- IORef.newIORef ([] :: [(Maybe MessageId, [MessageId], Text)])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  (lastReply, result) <- runEff $ runPrim $
    Chat.runChatWith
      defaultAgentMockChatDriver
        { agentReply = recordReply replies nextReplyId
        , agentMessageOutPolicy = \_ -> pure (Chat.ChunkedMessage 100)
        } $
        S.mapM_
          (\update -> liftIO $ IORef.modifyIORef' updates (<> [(update.responseId, rights update.sentMessageResults, update.answer)]))
          ( Chat.streamMultipleRepliesTo
              testMessage
              (S.breaks Text.null (S.each ["last ", "segment"] $> ("last segment" :: Text)))
          )
  let responseId = lastReply.responseId
  responseId @?= Just "1"
  result @?= "last segment"
  IORef.readIORef replies >>= (@?= [(Just "300", "last segment")])
  IORef.readIORef updates >>= (@?= [(Nothing, [], "last "), (Nothing, [], "last segment"), (Just "1", ["1"], "last segment")])

testEditableChatStreamingSplitsLongReplies :: IO ()
testEditableChatStreamingSplitsLongReplies = do
  replies <- IORef.newIORef ([] :: [(Maybe MessageId, Text)])
  edits <- IORef.newIORef ([] :: [(MessageId, Text)])
  updates <- IORef.newIORef ([] :: [(Maybe MessageId, [MessageId], Text)])
  nextReplyId <- IORef.newIORef (1 :: Integer)
  (lastReply, result) <- runEff $ runPrim $
    Chat.runChatWith
      defaultAgentMockChatDriver
        { agentReply = recordReply replies nextReplyId
        , agentEditMessage = recordEdit edits
        , agentMessageOutPolicy = \_ -> pure (Chat.EditableMessage 2 4)
        } $
        S.mapM_
          (\update -> liftIO $ IORef.modifyIORef' updates (<> [(update.responseId, rights update.sentMessageResults, update.answer)]))
          (Chat.streamReplyTo testMessage (S.each ["ab", "cd", "ef", "gh", "ij", "kl"] $> ("abcdefghijkl" :: Text)))
  let responseId = lastReply.responseId
  responseId @?= Just "1"
  result @?= "abcdefghijkl"
  IORef.readIORef replies >>= (@?= [(Just "300", "ab"), (Just "1", "ef"), (Just "2", "ij")])
  IORef.readIORef edits >>= (@?= [("1", "abcd"), ("2", "efgh"), ("3", "ijkl")])
  IORef.readIORef updates >>= (@?= [(Just "1", ["1"], "ab"), (Just "1", [], "abcd"), (Just "1", ["2"], "abcdef"), (Just "1", [], "abcdefgh"), (Just "1", ["3"], "abcdefghij"), (Just "1", [], "abcdefghijkl"), (Just "1", [], "abcdefghijkl")])

testUtf8ChatLimits :: IO ()
testUtf8ChatLimits =
  forM_ ["x", "é", "中", "😀"] $ \character ->
    forM_ [29996 .. 30000] $ \prefixLength -> do
      let prefix = Text.replicate prefixLength "a"
          suffix = Text.replicate 30001 character
          body = prefix <> suffix
          checkBodies bodies = do
            Text.concat bodies @?= body
            forM_ bodies $ \chunk -> do
              assertBool "nonempty chunk" (not (Text.null chunk))
              assertBool "at most 30000 UTF-8 bytes" (StrictByteString.length (TextEncoding.encodeUtf8 chunk) <= 30000)
      forM_ [False, True] $ \unthreaded -> do
        replies <- IORef.newIORef []
        nextReplyId <- IORef.newIORef 1
        _ <- runEff $ runPrim $ Chat.runChatWith
          defaultAgentMockChatDriver
            { agentReply = recordReply replies nextReplyId
            , agentMessageOutPolicy = \_ -> pure (Chat.EditableUtf8Message 2 30000)
            } $
            (if unthreaded then Chat.sendMessage else Chat.replyTo) testMessage body
        IORef.readIORef replies >>= checkBodies . map snd
      forM_ [[body], [prefix, character, Text.drop 1 suffix]] $ \chunks -> do
        replies <- IORef.newIORef []
        edits <- IORef.newIORef []
        nextReplyId <- IORef.newIORef 1
        (result, ()) <- runEff $ runPrim $ Chat.runChatWith
          defaultAgentMockChatDriver
            { agentReply = recordReply replies nextReplyId
            , agentEditMessage = recordEdit edits
            , agentMessageOutPolicy = \_ -> pure (Chat.EditableUtf8Message 2 30000)
            } $
            S.effects (Chat.streamReplyTo testMessage (S.each chunks))
        result.answer @?= body
        sent <- map snd <$> IORef.readIORef replies
        edited <- IORef.readIORef edits
        forM_ (sent <> map snd edited) $ \chunk ->
          assertBool "stream send/edit fits UTF-8 limit" (StrictByteString.length (TextEncoding.encodeUtf8 chunk) <= 30000)
        checkBodies [fromMaybe initial (List.lookup (integerMessageId n) (reverse edited)) | (n, initial) <- zip [1..] sent]

testChunkedActiveThreadAliasesEverySentReply :: IO ()
testChunkedActiveThreadAliasesEverySentReply = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let baseTranscript = startWithUser "hello"
      partialTranscript = appendAssistant "partial answer" baseTranscript
      resource = Concurrency.Handle (Concurrency.Id 1)
      cancel handleId = do
        liftIO $ IORef.modifyIORef' cancelled (handleId :)
        pure True
  active <- fromMaybe (error "expected active thread") <$> rememberActiveThread store "test-run" Nothing (Just (messageKey 1)) testMessage "hello" resource baseTranscript
  addActiveThreadMessage store active (messageKey 2)
  updateActiveThread active partialTranscript
  halted <- haltThread store cancel (messageKey 2)
  firstLookup <- lookupThreadTranscript store (messageKey 1)
  secondLookup <- lookupThreadTranscript store (messageKey 2)
  cancelledResources <- liftIO (IORef.readIORef cancelled)
  liftIO do
    halted @?= True
    cancelledResources @?= [Concurrency.Id 1]
    assertBool "finished user aliases should not become continuation points" (isNothing firstLookup)
    (show secondLookup :: String) @?= show (Just partialTranscript)

testHaltCommandCancelsCurrentThreadMessage :: IO ()
testHaltCommandCancelsCurrentThreadMessage = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let baseTranscript = startWithUser "hello"
      partialTranscript = appendAssistant "partial answer" baseTranscript
      activeHandle = Concurrency.Handle (Concurrency.Id 1)
      cancel handleId = do
        liftIO $ IORef.modifyIORef' cancelled (handleId :)
        pure True
      haltMessage = testMessage{text = "!halt", messageId = Just (integerMessageId 2), replyToMessageId = Nothing}
  active <- fromMaybe (error "expected active thread") <$> rememberActiveThread store "test-run" Nothing (Just (messageKey 1)) testMessage "hello" activeHandle baseTranscript
  addActiveThreadMessage store active (messageKey 2)
  updateActiveThread active partialTranscript
  halted <- haltThreadForMessage store cancel haltMessage
  currentLookup <- lookupThreadTranscript store (messageKey 2)
  cancelledHandles <- liftIO (IORef.readIORef cancelled)
  liftIO do
    halted @?= True
    cancelledHandles @?= [Concurrency.Id 1]
    (show currentLookup :: String) @?= show (Just partialTranscript)

testDeletingBotReplyHaltsActiveRun :: IO ()
testDeletingBotReplyHaltsActiveRun = do
  answers <- IORef.newIORef []
  remaining <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    store <- newThreadStore
    let triggerKey = messageKey 1
        replyKey = messageKey 2
        deleted = testMessage
          { eventKind = IncomingMessageDeleted
          , timestamp = Nothing
          , messageId = Just (integerMessageId 2)
          , text = ""
          }
    active <- fromMaybe (error "expected active thread") <$> rememberActiveThread store "deleted-run" Nothing (Just triggerKey) testMessage "hello" (Concurrency.Handle (Concurrency.Id 999)) (startWithUser "hello")
    addActiveThreadMessage store active replyKey
    runHandlers (askHandlers Agent.defaultToolConfig AgentTools.defaultTools askHandlerConfig store) deleted
    lookupActiveThreadRunId store triggerKey
  remaining @?= Nothing

testHaltCommandPrefersRepliedThreadMessage :: IO ()
testHaltCommandPrefersRepliedThreadMessage = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let transcript = startWithUser "hello"
      repliedHandle = Concurrency.Handle (Concurrency.Id 1)
      currentHandle = Concurrency.Handle (Concurrency.Id 2)
      cancel handleId = do
        liftIO $ IORef.modifyIORef' cancelled (handleId :)
        pure True
      haltMessage = testMessage{text = "!halt", messageId = Just (integerMessageId 2), replyToMessageId = Just (integerMessageId 1)}
  void $ rememberActiveThread store "replied-run" Nothing (Just (messageKey 1)) testMessage "hello" repliedHandle transcript
  void $ rememberActiveThread store "current-run" Nothing (Just (messageKey 2)) testMessage "hello" currentHandle transcript
  halted <- haltThreadForMessage store cancel haltMessage
  currentStillHalted <- haltThread store cancel (messageKey 2)
  cancelledHandles <- liftIO (IORef.readIORef cancelled)
  liftIO do
    halted @?= True
    currentStillHalted @?= True
    cancelledHandles @?= [Concurrency.Id 2, Concurrency.Id 1]

testHaltCommandRequiresOwnerOrSuperuser :: IO ()
testHaltCommandRequiresOwnerOrSuperuser = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let transcript = startWithUser "hello"
      cancel handleId = liftIO (IORef.modifyIORef' cancelled (handleId :)) $> True
      outsider = testMessage{senderId = Just "other", replyToMessageId = Just (integerMessageId 1)}
      superuser = outsider{digest = outsider.digest{senderIsSuperuser = True}}
  void $ rememberActiveThread store "test-run" Nothing (Just (messageKey 1)) testMessage "hello" (Concurrency.Handle (Concurrency.Id 1)) transcript
  outsiderHalted <- haltThreadForMessage store cancel outsider
  superuserHalted <- haltThreadForMessage store cancel superuser
  cancelledHandles <- liftIO (IORef.readIORef cancelled)
  liftIO do
    outsiderHalted @?= False
    superuserHalted @?= True
    cancelledHandles @?= [Concurrency.Id 1]

testActiveThreadWithoutPlatformReply :: IO ()
testActiveThreadWithoutPlatformReply = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let workerId = Concurrency.Id 1
      cancel handleId = liftIO (IORef.modifyIORef' cancelled (handleId :)) $> True
  active <- rememberActiveThread store "test-run" Nothing Nothing testMessage "run sleep 100 and say nothing" (Concurrency.Handle workerId) (startWithUser "hello")
  listed <- listActiveThreadsForMessage store testMessage
  halted <- haltActiveThreadsForMessage store cancel testMessage [workerId]
  remaining <- listActiveThreadsForMessage store testMessage
  cancelledHandles <- liftIO (IORef.readIORef cancelled)
  liftIO do
    isJust active @? "expected active thread handle"
    listed @?= [ActiveThreadInfo workerId "run sleep 100 and say nothing"]
    halted @?= [workerId]
    remaining @?= []
    cancelledHandles @?= [workerId]

testActiveThreadIdsAreStableAndChatScoped :: IO ()
testActiveThreadIdsAreStableAndChatScoped = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  cancelled <- liftIO (IORef.newIORef [])
  let otherChat = testMessageInChat 200
      transcript = startWithUser "hello"
      remember message responseId workerId prompt =
        void $ rememberActiveThread store [i|test-run-#{workerId}|] Nothing (Just (threadMessageKey message (integerMessageId responseId))) message prompt (Concurrency.Handle (Concurrency.Id workerId)) transcript
      cancel workerId = liftIO (IORef.modifyIORef' cancelled (<> [workerId])) $> True
  remember testMessage 1 11 "first prompt"
  remember testMessage 2 12 "second prompt"
  remember otherChat 3 13 "other chat"
  let outsider = testMessage{senderId = Just "other"}
      superuser = outsider{digest = outsider.digest{senderIsSuperuser = True}}
  outsiderListed <- listActiveThreadsForMessage store outsider
  outsiderHalted <- haltActiveThreadsForMessage store cancel outsider [Concurrency.Id 11]
  superuserListed <- listActiveThreadsForMessage store superuser
  listed <- listActiveThreadsForMessage store testMessage
  halted <- haltActiveThreadsForMessage store cancel testMessage [Concurrency.Id 12, Concurrency.Id 13]
  remaining <- listActiveThreadsForMessage store testMessage
  otherRemaining <- listActiveThreadsForMessage store otherChat
  cancelledIds <- liftIO (IORef.readIORef cancelled)
  liftIO do
    outsiderListed @?= []
    outsiderHalted @?= []
    superuserListed @?= [ActiveThreadInfo (Concurrency.Id 11) "first prompt", ActiveThreadInfo (Concurrency.Id 12) "second prompt"]
    listed @?= [ActiveThreadInfo (Concurrency.Id 11) "first prompt", ActiveThreadInfo (Concurrency.Id 12) "second prompt"]
    halted @?= [Concurrency.Id 12]
    remaining @?= [ActiveThreadInfo (Concurrency.Id 11) "first prompt"]
    otherRemaining @?= [ActiveThreadInfo (Concurrency.Id 13) "other chat"]
    cancelledIds @?= [Concurrency.Id 12]

testActiveThreadSteeringLifecycle :: IO ()
testActiveThreadSteeringLifecycle = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let transcript = startWithUser "hello"
      firstSteer =
        testMessage
          { messageId = Just (integerMessageId 2)
          , replyToMessageId = Just (integerMessageId 1)
          , text = "first"
          }
      secondSteer =
        firstSteer
          { messageId = Just (integerMessageId 3)
          , replyToMessageId = Just (integerMessageId 2)
          , text = "second"
          }
  active <- fromMaybe (error "expected active thread") <$> rememberActiveThread store "test-run" Nothing (Just (messageKey 1)) testMessage "hello" (Concurrency.Handle (Concurrency.Id 1)) transcript
  firstAccepted <- enqueueActiveThreadSteer store firstSteer (inputWithImages firstSteer.text [])
  secondAccepted <- enqueueActiveThreadSteer store secondSteer (inputWithImages secondSteer.text [])
  awaitActiveThreadSteers active
  awaitActiveThreadSteers active
  queued <- drainActiveThreadSteers active
  closed <- completeActiveThreadSteering active
  rejectedAfterClose <- enqueueActiveThreadSteer store secondSteer (inputWithImages "too late" [])
  finishActiveThread store active transcript
  steerAlias <- lookupThreadTranscript store (messageKey 2)
  racing <- fromMaybe (error "expected racing active thread") <$> rememberActiveThread store "racing-run" Nothing (Just (messageKey 10)) testMessage "race" (Concurrency.Handle (Concurrency.Id 2)) transcript
  let racingSteer =
        testMessage
          { messageId = Just (integerMessageId 11)
          , replyToMessageId = Just (integerMessageId 10)
          , text = "race"
          }
  raceResult <- Async.concurrently
    (enqueueActiveThreadSteer store racingSteer (inputWithImages racingSteer.text []))
    (completeActiveThreadSteering racing)
  finishActiveThread store racing transcript
  liftIO do
    firstAccepted @?= True
    secondAccepted @?= True
    map (.text) queued @?= ["first", "second"]
    closed @?= Nothing
    rejectedAfterClose @?= False
    assertBool "finished steer aliases should not become continuation points" (isNothing steerAlias)
    assertBool "enqueue wins with its value, or completion closes before enqueue" $
      raceResult == (True, Just [inputWithImages "race" []])
        || raceResult == (False, Nothing)

testConsoleSessionSteering :: IO ()
testConsoleSessionSteering = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let initialMessage = testMessage
        { platform = PlatformRPC
        , chatId = Nothing
        , chatAliases = ["work-1"]
        , senderId = Just "rpc-user"
        , messageId = Just "session-1"
        , replyToMessageId = Nothing
        , text = "first"
        }
      steerMessage :: IncomingMessage
      steerMessage = initialMessage
        { chatAliases = initialMessage.chatAliases
        , messageId = Just "session-2"
        , text = "second"
        }
      other :: IncomingMessage
      other = steerMessage{chatAliases = ["work-2"], messageId = Just "session-3"}
      transcript = startWithUser initialMessage.text
  active <- fromMaybe (error "expected active console thread") <$>
    rememberActiveSessionThread store (Session.SessionId "work-1") "run-1" Nothing (threadMessageKey initialMessage <$> initialMessage.messageId) initialMessage initialMessage.text (Concurrency.Handle (Concurrency.Id 1)) transcript
  duplicate <- rememberActiveSessionThread store (Session.SessionId "work-1") "run-2" Nothing Nothing steerMessage steerMessage.text (Concurrency.Handle (Concurrency.Id 2)) transcript
  accepted <- enqueueActiveSessionThreadSteer store (Session.SessionId "work-1") steerMessage (inputWithImages steerMessage.text [])
  rejectedOtherSession <- enqueueActiveSessionThreadSteer store (Session.SessionId "work-2") other (inputWithImages other.text [])
  awaitActiveThreadSteers active
  queued <- drainActiveThreadSteers active
  liftIO do
    accepted @?= True
    assertBool "one console session should own one active run" (isNothing duplicate)
    rejectedOtherSession @?= False
    map (.text) queued @?= ["second"]

testConsoleRestoresRequestedSession :: IO ()
testConsoleRestoresRequestedSession = do
  answers <- IORef.newIORef [chatAnswer "continued" []]
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing (Just "reply") Nothing) do
    firstSession <- Session.openSession (Just "first")
    secondSession <- Session.openSession (Just "second")
    Right (Just firstUser) <- Session.appendUserMessage (sessionSend firstSession.sessionId "first question")
    Right (Just firstAssistant) <- SessionStorage.appendMessage
      (Session.sessionIdText firstSession.sessionId) "assistant" "first answer" [] []
      (Just firstUser.messageId) (Just firstUser.messageId)
    Right (Just secondUser) <- Session.appendUserMessage (sessionSend secondSession.sessionId "second question")
    Right (Just secondAssistant) <- SessionStorage.appendMessage
      (Session.sessionIdText secondSession.sessionId) "assistant" "second answer" [] []
      (Just secondUser.messageId) (Just secondUser.messageId)
    persisted <- newThreadStore
    rememberThreadTranscript persisted (Just (consoleKey firstSession.sessionId firstAssistant.messageId))
      (appendAssistant "first answer" (startWithUser "first question"))
    rememberThreadTranscript persisted (Just (consoleKey secondSession.sessionId secondAssistant.messageId))
      (appendAssistant "second answer" (startWithUser "second question"))
    reconnected <- newThreadStore
    Right (Just followUp) <- Session.appendUserMessage (sessionSend firstSession.sessionId "first follow-up")
    let message = testMessage
          { platform = PlatformRPC
          , kind = ChatPrivate
          , chatId = Nothing
          , chatAliases = [Session.sessionIdText firstSession.sessionId]
          , senderId = Just (Session.sessionIdText firstSession.sessionId)
          , messageId = Just followUp.messageId
          , replyToMessageId = Nothing
          , text = followUp.text
          }
    before <- Concurrency.list
    runHandlers (consoleHandlers Agent.defaultToolConfig AgentTools.defaultTools consoleHandlerConfig reconnected) message
    afterSnapshot <- Concurrency.list
    let existing = map (.id) before.entries
    traverse_ (Concurrency.await . Concurrency.Handle . (.id))
      (filter ((`notElem` existing) . (.id)) afterSnapshot.entries)
    deleted <- Session.deleteSession secondSession.sessionId
    afterDelete <- newThreadStore
    removed <- lookupCommittedThreadTranscript afterDelete (consoleKey secondSession.sessionId secondAssistant.messageId)
    liftIO do
      deleted @?= True
      assertBool "deleting a session should remove its durable console transcript" (isNothing removed)
  requests <- IORef.readIORef captured
  case viaNonEmpty head requests of
    Nothing -> assertFailure "expected a console LLM request"
    Just request -> do
      chatMessageTextsByRole "user" request @?= ["first question", "first follow-up"]
      chatMessageTextsByRole "assistant" request @?= ["first answer"]
  where
    sessionSend sessionId text =
      Session.SessionSend
        { sessionId
        , text
        , imageUrls = []
        , attachments = []
        , replyToMessageId = Nothing
        }
    consoleKey sessionId messageId =
      ThreadMessageKey PlatformRPC (Just (textChatId (Session.sessionIdText sessionId))) messageId

testWebFetchMaxUsesLimitsCalls :: IO ()
testWebFetchMaxUsesLimitsCalls = do
  answers <- IORef.newIORef
    [ chatAnswer ""
        [ toolCall "call-1" "fetch_url" (Aeson.object ["url" Aeson..= ("https://example.test/1" :: Text)])
        , toolCall "call-2" "fetch_url" (Aeson.object ["url" Aeson..= ("https://example.test/2" :: Text)])
        ]
    , chatAnswer "done" []
    ]
  fetches <- IORef.newIORef (0 :: Int)
  (answer, _) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 (agentContext{Agent.toolConfig = Agent.defaultToolConfig{Agent.webFetch = True, Agent.webFetchMaxUses = Just 1}}) [fakeWebFetchTool fetches] (startWithUser "fetch twice")
  answer @?= "done"
  IORef.readIORef fetches >>= (@?= 1)

fakeWebFetchTool :: IOE :> es => IORef.IORef Int -> BotTool (Eff es)
fakeWebFetchTool fetches =
  AgentTool.withDescription "fake web fetch"
  $ AgentTool.toolWithRunState "fetch_url" AgentTool.noArguments
      (\context -> newUseLimiter context.toolConfig.webFetchMaxUses)
      \checkUseLimit -> do
        raise checkUseLimit >>= \case
          UseLimitReached currentUses ->
            pure (Agent.toolText [i|fetch_url use limit reached for this agent run: #{currentUses}.|])
          UseAllowed -> do
            liftIO $ IORef.modifyIORef' fetches (+ 1)
            pure (Agent.toolText "fetched")

testThreadRepliesKeepSnapshots :: IO ()
testThreadRepliesKeepSnapshots = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let firstTranscript = startWithUser "first"
      secondTranscript = appendAssistant "second" firstTranscript
  rememberThreadTranscript store (Just (messageKey 1)) firstTranscript
  rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 2)) secondTranscript
  firstLookup <- lookupThreadTranscript store (messageKey 1)
  secondLookup <- lookupThreadTranscript store (messageKey 2)
  liftIO do
    (show firstLookup :: String) @?= show (Just firstTranscript)
    (show secondLookup :: String) @?= show (Just secondTranscript)

testRootRunOutputsShareThread :: IO ()
testRootRunOutputsShareThread = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let transcript = startWithUser "draw"
  active <- fromMaybe (error "expected active thread") <$> rememberActiveThread store "image-run" Nothing (Just (messageKey 10)) testMessage "draw" (Concurrency.Handle (Concurrency.Id 1)) transcript
  traverse_ (addActiveThreadMessage store active . messageKey) [11, 12, 13]
  finishActiveThread store active transcript
  rows <- loadThreadRows
  liftIO do
    map rowMessageId rows @?= ["11", "12", "13"]
    assertBool "one run's root outputs must share a thread id" (sameThreadStorageIds rows)

testThreadBranchesDoNotOverwriteSiblings :: IO ()
testThreadBranchesDoNotOverwriteSiblings = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let root = appendAssistant "root answer" (startWithUser "root")
      branchA = appendAssistant "A answer" (appendUser "A follow-up" root)
      branchB = appendAssistant "B answer" (appendUser "B follow-up" root)
      branchA2 = appendAssistant "A second answer" (appendUser "A second follow-up" branchA)
  rememberThreadTranscript store (Just (messageKey 1)) root
  rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 2)) branchA
  rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 3)) branchB
  rememberThreadTranscriptFrom store (Just (messageKey 2)) (Just (messageKey 4)) branchA2
  rootLookup <- lookupThreadTranscript store (messageKey 1)
  branchALookup <- lookupThreadTranscript store (messageKey 2)
  branchBLookup <- lookupThreadTranscript store (messageKey 3)
  branchA2Lookup <- lookupThreadTranscript store (messageKey 4)
  liftIO do
    (show rootLookup :: String) @?= show (Just root)
    (show branchALookup :: String) @?= show (Just branchA)
    (show branchBLookup :: String) @?= show (Just branchB)
    (show branchA2Lookup :: String) @?= show (Just branchA2)

testThreadLookupIsScopedByChat :: IO ()
testThreadLookupIsScopedByChat = runEff $ runConcurrent $ runPrim $ runTestLog $ StorageSQLite.runStorageSQLitePath ":memory:" $ Media.runMediaPassthrough do
  store <- newThreadStore
  let chatA = testMessageInChat 100
      chatB = testMessageInChat 200
      keyA = threadMessageKey chatA
      keyB = threadMessageKey chatB
      transcriptA = appendAssistant "answer A" (startWithUser "from chat A")
      transcriptB = appendAssistant "answer B" (startWithUser "from chat B")
  rememberThreadTranscript store (Just (keyA "1")) transcriptA
  rememberThreadTranscript store (Just (keyB "1")) transcriptB
  lookupA <- lookupThreadTranscript store (keyA "1")
  lookupB <- lookupThreadTranscript store (keyB "1")
  liftIO do
    (show lookupA :: String) @?= show (Just transcriptA)
    (show lookupB :: String) @?= show (Just transcriptB)

testThreadBranchesPersistThroughSQLiteReload :: IO ()
testThreadBranchesPersistThroughSQLiteReload =
  withSQLiteTempPath "thread-branches" \path -> runEff $ runConcurrent $ runPrim $ runTestLog do
    StorageSQLite.runStorageSQLitePath path $ Media.runMediaPassthrough do
      store <- newThreadStore
      let root = appendAssistant "root answer" (startWithUser "root")
          branchA = appendAssistant "A answer" (appendUser "A follow-up" root)
          branchB = appendAssistant "B answer" (appendUser "B follow-up" root)
      rememberThreadTranscript store (Just (messageKey 1)) root
      rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 2)) branchA
      rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 3)) branchB

      reloaded <- newThreadStore
      branchAAfterReload <- lookupThreadTranscript reloaded (messageKey 2)
      branchBAfterReload <- lookupThreadTranscript reloaded (messageKey 3)
      let branchA2 = appendAssistant "A second answer" (appendUser "A second follow-up" branchA)
      rememberThreadTranscriptFrom reloaded (Just (messageKey 2)) (Just (messageKey 4)) branchA2
      rows <- loadThreadRows
      branchA2AfterReload <- lookupThreadTranscript reloaded (messageKey 4)

      liftIO do
        (show branchAAfterReload :: String) @?= show (Just branchA)
        (show branchBAfterReload :: String) @?= show (Just branchB)
        (show branchA2AfterReload :: String) @?= show (Just branchA2)
        map rowMessageId rows @?= ["1", "2", "3", "4"]
        map rowParentMessageId rows @?= [Nothing, Just "1", Just "1", Just "2"]
        map payloadMessageCount rows @?= [2, 2, 2, 2]
        assertBool "all nodes in the reloaded tree keep the same thread storage id" (sameThreadStorageIds rows)

testConcurrentThreadStoresAllocateDistinctIds :: IO ()
testConcurrentThreadStoresAllocateDistinctIds =
  withSQLiteTempPath "concurrent-thread-ids" \path -> runEff $ runConcurrent $ runPrim $ runTestLog $
    StorageSQLite.runStorageSQLitePath path do
      firstStore <- newThreadStore
      secondStore <- newThreadStore
      void $ Async.concurrently
        (rememberThreadTranscript firstStore (Just (messageKey 1)) (startWithUser "first"))
        (rememberThreadTranscript secondStore (Just (messageKey 2)) (startWithUser "second"))
      ids <- map (.threadStorageId) <$> loadThreadRows
      liftIO $ case ids of
        [Just firstId, Just secondId] ->
          assertBool "concurrent root threads should have distinct storage ids" (firstId /= secondId)
        _ ->
          assertFailure [i|expected two persisted thread ids, got #{show ids :: String}|]

testThreadCacheMissLoadsEvictedParent :: IO ()
testThreadCacheMissLoadsEvictedParent =
  withSQLiteTempPath "thread-cache-miss" \path -> runEff $ runConcurrent $ runPrim $ runTestLog do
    StorageSQLite.runStorageSQLitePath path $ Media.runMediaPassthrough do
      store <- newThreadStore
      let root = appendAssistant "root answer" (startWithUser "root")
          child = appendAssistant "child answer" (appendUser "child follow-up" root)
      rememberThreadTranscript store (Just (messageKey 1)) root
      for_ [1000..1512] \messageId ->
        rememberThreadTranscript store (Just (messageKey messageId)) (startWithUser [i|filler #{messageId}|])
      rememberThreadTranscriptFrom store (Just (messageKey 1)) (Just (messageKey 2)) child
      rootLookup <- lookupThreadTranscript store (messageKey 1)
      childLookup <- lookupThreadTranscript store (messageKey 2)
      rows <- loadThreadRows
      let childRow = find ((== "2") . rowMessageId) rows
      liftIO do
        (show rootLookup :: String) @?= show (Just root)
        (show childLookup :: String) @?= show (Just child)
        (rowParentMessageId =<< childRow) @?= Just "1"
        (payloadMessageCount <$> childRow) @?= Just 2

testThreadStorageOmitsLargeToolResults :: IO ()
testThreadStorageOmitsLargeToolResults =
  withSQLiteTempPath "thread-large-tool-result" \dbPath ->
    withTempDir "thread-large-tool-result-media" \dir -> do
      let cfg = MediaConfig.defaultConfig{MediaConfig.cacheDir = dir </> "cache"}
          result = "<!doctype html><html><body>" <> Text.replicate 5000 "x" <> "</body></html>"
          resultBytes = TextEncoding.encodeUtf8 result
          answers = [chatAnswer "" [toolCall "call-1" "large_tool" (Aeson.object [])], chatAnswer "done" []]
      answerRef <- IORef.newIORef answers
      let runStack =
            runFileSystem
              . runProcess
              . runFail
              . runConcurrent
              . runPrim
              . runTestLog
              . StorageSQLite.runStorageSQLitePath dbPath
              . ConcurrencyManager.runConcurrencyManager
              . EffectfulResource.runResource
              . ResourceManager.runResourceManager
              . HTTP.runHTTP
              . runTimeout
              . MediaInterpreter.runMedia cfg
      runResult <- runEff $ runStack do
        store <- newThreadStore
        (_answer, transcript) <- LLMTest.runLLMWith
          (\_ -> S.yield "unused text stream answer" $> "unused text stream answer")
          (\_ _ -> S.yield "unused image answer" $> "unused image answer")
          (\_ _ _ _ -> S.yield "unused image edit answer" $> "unused image edit answer")
          (\_ _ -> S.yield "unused audio answer" $> "unused audio answer")
          (\_ _ -> do
              answer <- liftIO (popAnswer answerRef)
              case answer of
                LLM.ChatFinalAnswer{content} ->
                  S.yield content
                LLM.ChatToolRequest{content}
                  | Text.null content -> pure ()
                  | otherwise -> S.yield content
              pure answer)
          $
            AgentAudit.runAgentAudit $
              Chat.runChatWith NoopChatDriver do
                agentRun <- startTestRuntime 4 agentContext [largeResultTool result]
                timings <- ToolTiming.newToolTimings
                let program = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
                outputs S.:> agentResult <- S.toList (Agent.agentStream program (startWithUser "fetch"))
                pure (agentOutputText outputs, agentResult.transcript)
        rememberThreadTranscript store (Just (messageKey 1)) transcript
        loaded <- lookupThreadTranscript store (messageKey 1)
        storedRows <- loadThreadRows
        mediaFiles <- Media.listMediaFiles
        pure (loaded, storedRows, mediaFiles)
      (cachedLookup, rows, files) <- either assertFailure pure runResult
      case cachedLookup of
        Just loaded ->
          assertBool "cached lookup should contain omitted marker" ("[tool result omitted;" `Text.isInfixOf` Text.unlines (toolOutputs loaded))
        Nothing ->
          assertFailure "expected cached thread"
      case rows of
        [row] -> do
          contents <- decodeStoredToolContents row
          case contents of
            [stored] -> do
              assertBool "large thread tool result is replaced by omitted marker" ("[tool result omitted;" `Text.isPrefixOf` stored)
              assertBool "thread marker keeps inferred HTML MIME" ("mime=text/html; charset=utf-8" `Text.isInfixOf` stored)
              assertBool "thread marker points to media cache" ("media_id=mf_" `Text.isInfixOf` stored)
              assertBool "thread marker keeps a preview" ("preview=\"<!doctype html>" `Text.isInfixOf` stored)
              assertBool "thread row should not retain the full result tail" (not ("</body></html>" `Text.isInfixOf` stored))
            other ->
              assertFailure [i|expected one stored tool result, got #{length other}|]
        other ->
          assertFailure [i|expected one thread row, got #{length other}|]
      case files of
        [file] -> do
          file.mimeType @?= "text/html; charset=utf-8"
          file.size @?= StrictByteString.length resultBytes
        other ->
          assertFailure [i|expected one cached result file, got #{length other}|]

largeResultTool :: Text -> BotTool (Eff es)
largeResultTool result =
  AgentTool.withDescription "fake large result"
  $ AgentTool.tool "large_tool" AgentTool.noArguments
      (pure (Agent.toolText result))

testTranscriptOmitsBase64GeneratedImageContext :: IO ()
testTranscriptOmitsBase64GeneratedImageContext = do
  let base64Image = "data:image/png;base64,AAAA"
      transcript = appendAssistant (ReplyBody.imageDirective base64Image) (startWithUser "draw")
      encoded = TextEncoding.decodeUtf8 (LazyByteString.toStrict (Aeson.encode transcript))
  imageContextUrls transcript @?= []
  assertBool "transcript should not retain base64 image payloads" (not (base64Image `Text.isInfixOf` encoded))
  assertBool "transcript should keep a small generated-image marker" ("Generated image." `Text.isInfixOf` encoded)

testLLMRequestOmitsBase64GeneratedImageContext :: IO ()
testLLMRequestOmitsBase64GeneratedImageContext = do
  captured <- IORef.newIORef ([] :: [[LLM.ChatMessage]])
  answers <- IORef.newIORef [chatAnswer "ok" []]
  let base64Image = "data:image/png;base64," <> Text.replicate 160 "A"
      transcript =
        appendUser
          "what did you draw?"
          (appendAssistant (ReplyBody.imageDirective base64Image) (startWithUser "draw"))
  _ <- runAgentCapturingMessages captured answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 1 agentContext AgentTools.defaultTools transcript
  requests <- IORef.readIORef captured
  let encoded = jsonText requests
  assertBool "captured LLM request should not contain generated image base64" (not (base64Image `Text.isInfixOf` encoded))
  assertBool "captured LLM request should retain generated-image marker" ("Generated image." `Text.isInfixOf` encoded)

testTranscriptJsonRemainsListCompatible :: IO ()
testTranscriptJsonRemainsListCompatible = do
  let transcript = appendAssistant "answer" (appendUser "follow-up" (startWithUser "hello"))
      encoded = Aeson.encode transcript
      decoded = Aeson.eitherDecode encoded :: Either String Transcript
      encodedValue = Aeson.eitherDecode encoded :: Either String Aeson.Value
  case decoded of
    Left err ->
      assertFailure err
    Right roundTripped ->
      (show roundTripped :: String) @?= show transcript
  encodedValue @?=
    Right (Aeson.object ["messages" Aeson..= Foldable.toList transcript.messages])

testMemoryToolManagesCurrentSenderMemory :: IO ()
testMemoryToolManagesCurrentSenderMemory = withMemoryTempDir \dir -> do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "sender_memory" (Aeson.object ["action" Aeson..= ("replace" :: Text), "memory" Aeson..= ("Prefers concise Chinese answers." :: Text), "message" Aeson..= ("Record response preference" :: Text)])]
    , chatAnswer "" [toolCall "call-2" "sender_memory" (Aeson.object ["action" Aeson..= ("view" :: Text), "message" Aeson..= ("Inspect sender memory" :: Text)])]
    , chatAnswer "" [toolCall "call-3" "sender_memory" (Aeson.object ["action" Aeson..= ("clear" :: Text), "message" Aeson..= ("Remove response preference" :: Text)])]
    , chatAnswer "done" []
    ]
  (answer, _) <- runAgentWithMemory (MemoryStore.MemoryConfig dir) answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 8 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "remember this")
  answer @?= "done"
  exists <- doesFileExist (dir </> "telegram" </> "sender" </> "200.md")
  exists @?= False
  doesDirectoryExist (dir </> ".git") >>= (@?= True)
  commitSubjects <- Process.readProcess "git" ["-C", dir, "log", "--format=%s"] ""
  Text.lines (Text.pack commitSubjects) @?= ["Remove response preference", "Record response preference", "Initialize memory"]

testMemoryToolManagesCurrentChatMemory :: IO ()
testMemoryToolManagesCurrentChatMemory = withMemoryTempDir \dir -> do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "chat_memory" (Aeson.object ["action" Aeson..= ("replace" :: Text), "memory" Aeson..= ("This chat prefers terse status updates." :: Text), "message" Aeson..= ("Record chat response style" :: Text)])]
    , chatAnswer "" [toolCall "call-2" "chat_memory" (Aeson.object ["action" Aeson..= ("view" :: Text), "message" Aeson..= ("Inspect chat memory" :: Text)])]
    , chatAnswer "" [toolCall "call-3" "chat_memory" (Aeson.object ["action" Aeson..= ("clear" :: Text), "message" Aeson..= ("Remove chat response style" :: Text)])]
    , chatAnswer "done" []
    ]
  (answer, _) <- runAgentWithMemory (MemoryStore.MemoryConfig dir) answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 8 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "remember this chat")
  answer @?= "done"
  exists <- doesFileExist (dir </> "telegram" </> "chat" </> "100.md")
  exists @?= False

testMemoryToolEnforcesLengthLimit :: IO ()
testMemoryToolEnforcesLengthLimit = withMemoryTempDir \dir -> do
  let longMemory = Text.replicate 1001 "x"
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "sender_memory" (Aeson.object ["action" Aeson..= ("replace" :: Text), "memory" Aeson..= longMemory, "message" Aeson..= ("Record oversized memory" :: Text)])]
    , chatAnswer "rejected" []
    ]
  (answer, _) <- runAgentWithMemory (MemoryStore.MemoryConfig dir) answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 agentContext AgentTools.defaultTools (startWithEnabledTools ["work"] "remember too much")
  answer @?= "rejected"
  exists <- doesFileExist (dir </> "telegram" </> "sender" </> "200.md")
  exists @?= False

testMemoryCommitMessageValidation :: IO ()
testMemoryCommitMessageValidation = do
  assertBool "empty messages are rejected" (isLeft (MemoryStore.memoryCommitMessage "  "))
  assertBool "multiline messages are rejected" (isLeft (MemoryStore.memoryCommitMessage "first\nsecond"))
  assertBool "messages over 72 characters are rejected" (isLeft (MemoryStore.memoryCommitMessage (Text.replicate 73 "x")))
  assertBool "short messages are accepted" (isRight (MemoryStore.memoryCommitMessage "Record preference"))

testMemoryUpdateRollsBackOnCommitFailure :: IO ()
testMemoryUpdateRollsBackOnCommitFailure = withMemoryTempDir \dir -> do
  let cfg = MemoryStore.MemoryConfig dir
      scope = MemoryStore.SenderMemory PlatformTelegram "200"
      runStore = runEff . runFileSystem . runProcess
  runStore do
    MemoryStore.initializeMemoryRepo cfg
    MemoryStore.replaceMemory cfg scope (testMemoryCommitMessage "Record old memory") "old memory"

  let hook = dir </> ".git" </> "hooks" </> "pre-commit"
  TextIO.writeFile hook "#!/bin/sh\nexit 1\n"
  permissions <- getPermissions hook
  setPermissions hook permissions{executable = True}

  (result, current) <- runStore do
    result <- trySync (MemoryStore.replaceMemory cfg scope (testMemoryCommitMessage "Record new memory") "new memory")
    current <- MemoryStore.loadMemory cfg scope
    pure (result, current)
  case result of
    Left _ -> pure ()
    Right () -> assertFailure "memory update unexpectedly succeeded"
  current @?= Just "old memory"
  Process.readProcess "git" ["-C", dir, "status", "--porcelain"] "" >>= (@?= "")

testRunBashCapturesStdoutAndStderr :: IO ()
testRunBashCapturesStdoutAndStderr = withTempDir "run-bash working directory" \dir -> do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "run_bash" (Aeson.object ["script" Aeson..= ("printf stdout; printf stderr >&2; [[ -n $BASH_VERSION ]] && pwd" :: Text), "working_directory" Aeson..= dir, "timeout_seconds" Aeson..= (5 :: Int)])]
    , chatAnswer "done" []
    ]
  (answer, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 superuserContext AgentTools.defaultTools (startWithEnabledTools ["work"] "run command")
  answer @?= "done"
  let output = Text.unlines (toolOutputs transcript)
  assertBool "working directory is used by Bash" (Text.pack dir `Text.isInfixOf` output)
  assertBool "stdout is included" ("stdout:\nstdout" `Text.isInfixOf` output)
  assertBool "stderr is included" ("stderr:\nstderr" `Text.isInfixOf` output)
  assertBool "exit code is included" ("exit code: ExitSuccess" `Text.isInfixOf` output)

testRunBashRejectsInvalidWorkingDirectories :: IO ()
testRunBashRejectsInvalidWorkingDirectories =
  forM_ ["", "   ", "bad\NULpath"] \directory -> do
    answers <- IORef.newIORef
      [ chatAnswer "" [toolCall "call-1" "run_bash" (Aeson.object
          [ "script" Aeson..= ("printf should-not-run" :: Text)
          , "working_directory" Aeson..= (directory :: Text)
          ])]
      , chatAnswer "done" []
      ]
    (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
      runTestAgent 4 superuserContext AgentTools.defaultTools (startWithEnabledTools ["work"] "run command")
    let output = Text.unlines (toolOutputs transcript)
    assertBool "invalid directory is rejected" ("working_directory must not" `Text.isInfixOf` output)
    assertBool "script was not executed" (not ("should-not-run" `Text.isInfixOf` output))

testRunBashLargeTimeout :: IO ()
testRunBashLargeTimeout = do
  let seconds = maxBound `div` 32 + 1 :: Int
      script = "sleep 0.02; printf completed"
  direct <- runEff $ runFailIO $ runConcurrent $ runTimeout $ TypedProcess.runTypedProcess $
    runBashSafe seconds script
  assertBool "direct execution completed" ("completed" `Text.isInfixOf` direct)
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "run_bash" (Aeson.object
        ["script" Aeson..= script, "timeout_seconds" Aeson..= seconds])]
    , chatAnswer "done" []
    ]
  (_, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 superuserContext AgentTools.defaultTools (startWithEnabledTools ["work"] "run command")
  assertBool "streaming execution completed" ("completed" `Text.isInfixOf` Text.unlines (toolOutputs transcript))

testRunBashKillsTimedOutProcess :: IO ()
testRunBashKillsTimedOutProcess = do
  answers <- IORef.newIORef
    [ chatAnswer "" [toolCall "call-1" "run_bash" (Aeson.object ["script" Aeson..= ("sleep 2; printf late" :: Text), "timeout_seconds" Aeson..= (1 :: Int)])]
    , chatAnswer "done" []
    ]
  (answer, transcript) <- runAgentWith answers (ChatMock Nothing Nothing Nothing) do
    runTestAgent 4 superuserContext AgentTools.defaultTools (startWithEnabledTools ["work"] "run slow command")
  answer @?= "done"
  let output = Text.unlines (toolOutputs transcript)
  assertBool ("timeout is reported in: " <> Text.unpack output) ("Script timed out after 1 seconds and was killed." `Text.isInfixOf` output)
  assertBool ("post-timeout output is not included in: " <> Text.unpack output) (not ("late" `Text.isInfixOf` output))

testRunBashKillsProcessGroupWhenCancelled :: IO ()
testRunBashKillsProcessGroupWhenCancelled = withTempDir "run-bash-cancel" \dir -> do
  let pidPath = dir </> "child.pid"
      script = [i|sleep 60 & echo $! > #{pidPath}; wait|]
  childPid <- runEff $ runFailIO $ runConcurrent $ runTimeout $ runProcess $ TypedProcess.runTypedProcess do
    bashThread <- Async.async (runBashSafe 30 script)
    waitUntil (liftIO (doesFileExist pidPath))
    pidText <- liftIO (TextIO.readFile pidPath)
    pid <- maybe (liftIO (assertFailure [i|invalid child pid: #{pidText}|])) pure (readMaybe (Text.unpack pidText))
    Async.cancel bashThread
    void (Async.waitCatch bashThread)
    waitUntil (liftIO (not <$> isProcessAlive pid))
    pure pid
  alive <- isProcessAlive childPid
  assertBool [i|child process #{childPid} should be killed when run_bash is cancelled|] (not alive)

isProcessAlive :: Integer -> IO Bool
isProcessAlive pid =
  (signalProcess nullSignal (fromInteger pid) $> True)
    `catchIOError` \_ -> pure False

testLLMResponseTimeoutSummaryIsConcise :: IO ()
testLLMResponseTimeoutSummaryIsConcise = do
  request <- HTTP.parseRequest "https://api.example.test/v1/chat/completions"
  let err = toException (HTTP.HttpExceptionRequest request HTTP.ResponseTimeout)
  LLM.llmExceptionSummary err @?= "HTTP error: ResponseTimeout"

testLLMExceptionSummaryDescribesLLMErrors :: IO ()
testLLMExceptionSummaryDescribesLLMErrors =
  LLM.llmExceptionSummary (toException (LLM.LLMException "OpenAI response was empty: no text output."))
    @?= "LLM error: OpenAI response was empty: no text output."

testLLMStatusErrorSummaryIsConcise :: IO ()
testLLMStatusErrorSummaryIsConcise = do
  err <- expiredQQImageReqException
  let summary = LLM.llmExceptionSummary err
  assertBool "summary includes status" ("HTTP error: 400 Bad Request\n{" `Text.isPrefixOf` summary)
  assertBool "summary includes provider error JSON" ("\"error\"" `Text.isInfixOf` summary)
  assertBool "summary includes provider message" ("Error while downloading https://multimedia.nt.qq.com.cn/download" `Text.isInfixOf` summary)
  assertBool "summary omits the request dump" (not ("responseOriginalRequest" `Text.isInfixOf` summary))

testAgentFailureSummarizesReqHttpErrors :: IO ()
testAgentFailureSummarizesReqHttpErrors = do
  err <- expiredQQImageReqException
  let summary = LLM.llmExceptionSummary err
  let failure = AgentTypes.failureFromException err
  failure.userMessage @?= summary

expiredQQImageReqException :: IO SomeException
expiredQQImageReqException = do
  request <- HTTP.parseRequest "https://api.example.test/v1/chat/completions"
  let response = HTTPInternal.Response
        { HTTPInternal.responseStatus = HTTPStatus.status400
        , HTTPInternal.responseVersion = HTTPVersion.http11
        , HTTPInternal.responseHeaders = []
        , HTTPInternal.responseBody = ()
        , HTTPInternal.responseCookieJar = HTTP.createCookieJar []
        , HTTPInternal.responseClose' = HTTPInternal.ResponseClose (pure ())
        , HTTPInternal.responseOriginalRequest = request
        , HTTPInternal.responseEarlyHints = []
        }
      httpErr = HTTP.HttpExceptionRequest request (HTTP.StatusCodeException response expiredQQImageErrorBody)
  pure (toException (Req.VanillaHttpException httpErr))

expiredQQImageErrorBody :: ByteString
expiredQQImageErrorBody =
  LazyByteString.toStrict $
    Aeson.encode $
      Aeson.object
        [ "error" Aeson..= Text.unlines
            [ "Error: Current provider response failed: {'detail': '{"
            , "  \"error\": {"
            , "    \"message\": \"Error while downloading https://multimedia.nt.qq.com.cn/download?appid=1407&rkey=secret. Upstream status code: 400.\","
            , "    \"param\": \"url\","
            , "    \"code\": \"invalid_value\""
            , "  }"
            , "}'}"
            ]
        ]

withMemoryTempDir :: (FilePath -> IO a) -> IO a
withMemoryTempDir action = do
  withTempDir "memory-test" action

withIsolatedMemoryConfig :: MemoryStore.MemoryConfig -> (MemoryStore.MemoryConfig -> IO a) -> IO a
withIsolatedMemoryConfig cfg action
  | cfg.dir == "/tmp/cosmobot-agent-spec-unused" =
      withMemoryTempDir (action . MemoryStore.MemoryConfig)
  | otherwise = action cfg

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir label action = do
  runEff $ runFileSystem do
    root <- FS.getTemporaryDirectory
    unique <- liftIO (hashUnique <$> newUnique)
    let dir = root </> [i|cosmobot-#{label}-#{unique}|]
    bracket
      (FS.createDirectory dir $> dir)
      FS.removeDirectoryRecursive
      (liftIO . action)

withSQLiteTempPath :: String -> (FilePath -> IO a) -> IO a
withSQLiteTempPath label action =
  withTempDir label \dir ->
    action (dir </> "test.sqlite")

sameThreadStorageIds :: [ThreadRow] -> Bool
sameThreadStorageIds rows =
  case map (.threadStorageId) rows of
    [] ->
      True
    firstId : rest ->
      isJust firstId && all (== firstId) rest

payloadMessageCount :: ThreadRow -> Int
payloadMessageCount row =
  case Aeson.eitherDecodeStrict' (TextEncoding.encodeUtf8 row.messagesJson) :: Either String [LLM.ChatMessage] of
    Left err ->
      error (Text.pack err)
    Right messages ->
      length messages

decodeStoredToolContents :: ThreadRow -> IO [Text]
decodeStoredToolContents row =
  case Aeson.eitherDecodeStrict' (TextEncoding.encodeUtf8 row.messagesJson) :: Either String [LLM.ChatMessage] of
    Left err ->
      assertFailure err
    Right messages ->
      pure
        [ text
        | message <- messages
        , message.role == "tool"
        , Just (LLM.TextContent text) <- [message.content]
        ]

rowMessageId :: ThreadRow -> MessageId
rowMessageId row =
  row.messageKey.messageId

rowParentMessageId :: ThreadRow -> Maybe MessageId
rowParentMessageId row =
  (.messageId) <$> row.parentMessageKey

messageKey :: Integer -> ThreadMessageKey
messageKey =
  threadMessageKey testMessage . integerMessageId

testMessageInChat :: Integer -> IncomingMessage
testMessageInChat chatId =
  IncomingMessage
    { eventKind = IncomingMessageCreated
    , replyQuote = Nothing
    , timestamp = Nothing
    , platform = testMessage.platform
    , kind = testMessage.kind
    , chatId = Just (integerChatId chatId)
    , chatAliases = testMessage.chatAliases
    , chatDisplayName = testMessage.chatDisplayName
    , digest = testMessage.digest
    , senderId = testMessage.senderId
    , senderUsername = testMessage.senderUsername
    , senderDisplayName = testMessage.senderDisplayName
    , senderGlobalDisplayName = testMessage.senderGlobalDisplayName
    , messageId = testMessage.messageId
    , replyToMessageId = testMessage.replyToMessageId
    , mentions = testMessage.mentions
    , mentionUsernames = testMessage.mentionUsernames
    , imageUrls = testMessage.imageUrls
    , files = testMessage.files
    , text = testMessage.text
    , raw = testMessage.raw
    }

testMessageWithImages :: [Text] -> IncomingMessage
testMessageWithImages imageUrls =
  IncomingMessage
    { eventKind = IncomingMessageCreated
    , replyQuote = Nothing
    , timestamp = Nothing
    , platform = testMessage.platform
    , kind = testMessage.kind
    , chatId = testMessage.chatId
    , chatAliases = testMessage.chatAliases
    , chatDisplayName = testMessage.chatDisplayName
    , digest = testMessage.digest
    , senderId = testMessage.senderId
    , senderUsername = testMessage.senderUsername
    , senderDisplayName = testMessage.senderDisplayName
    , senderGlobalDisplayName = testMessage.senderGlobalDisplayName
    , messageId = testMessage.messageId
    , replyToMessageId = testMessage.replyToMessageId
    , mentions = testMessage.mentions
    , mentionUsernames = testMessage.mentionUsernames
    , imageUrls = imageUrls
    , files = testMessage.files
    , text = testMessage.text
    , raw = testMessage.raw
    }

chatLogMessage :: Integer -> Text -> Integer -> Text -> IncomingMessage
chatLogMessage messageId senderId chatId text =
  testMessage
    { messageId = Just (integerMessageId messageId)
    , senderId = Just senderId
    , chatId = Just (integerChatId chatId)
    , text = text
    }

toolOutputBody :: Text -> Text
toolOutputBody = fst . Text.breakOn "\n[tool_call.elapsed_time: "

assertTimedToolOutputs :: Transcript -> [Text] -> IO ()
assertTimedToolOutputs transcript expected = do
  let outputs = toolOutputs transcript
      parts = map (Text.breakOn "\n[tool_call.elapsed_time: ") outputs
  map fst parts @?= expected
  for_ parts \(_, annotation) -> do
    Text.count "[tool_call.elapsed_time:" annotation @?= 1
    assertBool "timing suffix has units" ("s]" `Text.isSuffixOf` annotation)

toolOutputs :: Transcript -> [Text]
toolOutputs (Transcript messages) =
  [ text
  | message <- Foldable.toList messages
  , message.role == "tool"
  , message.toolCallId /= Just testEnableToolCallId
  , Just (LLM.TextContent text) <- [message.content]
  ]

testEnableToolCallId :: Text
testEnableToolCallId = "test-enable-tools"

startWithEnabledTools :: [Text] -> Text -> Transcript
startWithEnabledTools tags prompt =
  appendUser prompt $
    Transcript
      ( enabledRequest.messages
      <> Seq.fromList
          [ LLM.assistantAnswer (chatAnswer "" [call])
          , LLM.toolResult call "Enabled."
          ]
      )
  where
    enabledRequest = startWithUser "Enable tools for this thread."
    call = toolCall testEnableToolCallId "tool_enable" (Aeson.object ["tags" Aeson..= tags])

transcriptMessagesList :: Transcript -> [LLM.ChatMessage]
transcriptMessagesList (Transcript messages) =
  Foldable.toList messages

showSeparatedOutputs :: [Agent.Output] -> String
showSeparatedOutputs =
  show . map render
  where
    render :: Agent.Output -> (String, Text)
    render = \case
      Agent.ContentDelta text ->
        ("content", text)
      Agent.ToolCallNotification calls ->
        ("tool", Text.intercalate ", " (toList (fmap (.name) calls)))
      Agent.ReplyBoundary ->
        ("boundary", "")

decodeSingleChatLogToolOutput :: Transcript -> IO [Aeson.Value]
decodeSingleChatLogToolOutput transcript =
  case toolOutputs transcript of
    [output] ->
      case Aeson.eitherDecodeStrict' (TextEncoding.encodeUtf8 (toolOutputBody output)) of
        Left err ->
          assertFailure err >> pure []
        Right entries ->
          pure entries
    outputs ->
      assertFailure [i|expected one tool output, got #{length outputs}|] >> pure []

streamAnswerText :: [Agent.Output] -> Text
streamAnswerText =
  Text.strip . foldMap \case
    Agent.ContentDelta text ->
      text
    Agent.ToolCallNotification{} ->
      ""
    Agent.ReplyBoundary ->
      ""

imageContextUrls :: Transcript -> [Text]
imageContextUrls (Transcript messages) =
  [ url
  | message <- Foldable.toList messages
  , message.role == "synthetic"
  , Just (LLM.PartsContent parts) <- [message.content]
  , LLM.ImageUrlPart url <- parts
  ]

requestUserImageUrls :: [LLM.ChatMessage] -> [Text]
requestUserImageUrls messages =
  [ url
  | message <- messages
  , message.role == "user"
  , Just (LLM.PartsContent parts) <- [message.content]
  , LLM.ImageUrlPart url <- parts
  ]

chatMessageTextsByRole :: Text -> [LLM.ChatMessage] -> [Text]
chatMessageTextsByRole role messages =
  [ text
  | message <- messages
  , message.role == role
  , text <- chatMessageTextParts message
  ]

decodedToolResults :: [LLM.ChatMessage] -> [Aeson.Value]
decodedToolResults messages =
  mapMaybe (Aeson.decodeStrict' . TextEncoding.encodeUtf8 . toolOutputBody) (chatMessageTextsByRole "tool" messages)

resumedContinuationValues :: [LLM.ChatMessage] -> [Aeson.Value]
resumedContinuationValues =
  mapMaybe (AesonTypes.parseMaybe (Aeson.withObject "resumed continuation" (Aeson..: AesonKey.fromText "value")))
    . decodedToolResults

chatMessageTextParts :: LLM.ChatMessage -> [Text]
chatMessageTextParts message =
  case message.content of
    Just (LLM.TextContent text) ->
      [text]
    Just (LLM.PartsContent parts) ->
      [text | LLM.TextPart text <- parts]
    Nothing ->
      []

requestRoles :: [LLM.ChatMessage] -> [Text]
requestRoles =
  map (.role)

imageGenerateCall :: LLM.ImageRequestOptions -> LLM.ChatMessage -> ImageGenerateCall
imageGenerateCall options message =
  ImageGenerateCall
    { prompt = messagePromptText message
    , imageRefs = messageImageRefs message
    , options = options
    }

audioGenerateCall :: LLM.AudioRequestOptions -> LLM.ChatMessage -> AudioGenerateCall
audioGenerateCall options message =
  AudioGenerateCall
    { prompt = messagePromptText message
    , options = options
    }

messagePromptText :: LLM.ChatMessage -> Text
messagePromptText message =
  case message.content of
    Just (LLM.TextContent text) ->
      text
    Just (LLM.PartsContent parts) ->
      Text.concat [text | LLM.TextPart text <- parts]
    Nothing ->
      ""

messageImageRefs :: LLM.ChatMessage -> [Text]
messageImageRefs message =
  case message.content of
    Just (LLM.PartsContent parts) ->
      [url | LLM.ImageUrlPart url <- parts]
    _ ->
      []

runAgentWith
  :: IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWith answers chatMock action =
  runAgentWithMemory (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused") answers chatMock action

runAgentWithImageGenerate
  :: IORef.IORef [LLM.ChatAnswer]
  -> IORef.IORef [ImageGenerateCall]
  -> Text
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithImageGenerate answers generateCalls generateAnswer chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    Nothing
    answers
    chatMock
    Nothing
    (\options messages -> do
        IORef.modifyIORef' generateCalls (<> map (imageGenerateCall options) messages)
        pure generateAnswer)
    (\_ _ _ _ -> pure "unused image edit answer")
    action

runAgentWithImageEdit
  :: IORef.IORef [LLM.ChatAnswer]
  -> IORef.IORef [ImageEditCall]
  -> Text
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithImageEdit answers editCalls editAnswer chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageEdit
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    Nothing
    answers
    chatMock
    (\options prompt imageRefs maskRef -> do
        IORef.modifyIORef' editCalls (<> [ImageEditCall{prompt, imageRefs, maskRef, options}])
        pure editAnswer)
    action

runAgentWithImageEditAndReferencedMessage
  :: IORef.IORef [LLM.ChatAnswer]
  -> IORef.IORef [ImageEditCall]
  -> Text
  -> Maybe ReferencedMessage
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithImageEditAndReferencedMessage answers editCalls editAnswer referencedMessage chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageEditAndReferenced
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    defaultTestSkillsConfig
    rendered
    Nothing
    answers
    chatMock
    referencedMessage
    (\options prompt imageRefs maskRef -> do
        IORef.modifyIORef' editCalls (<> [ImageEditCall{prompt, imageRefs, maskRef, options}])
        pure editAnswer)
    action

runAgentCapturingMessages
  :: IORef.IORef [[LLM.ChatMessage]]
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentCapturingMessages captured answers chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemoryAndTypstAndCapture
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    rendered
    (Just captured)
    answers
    chatMock
    action

runAgentCapturingMessagesWithSkills
  :: SkillsStore.SkillsConfig
  -> IORef.IORef [[LLM.ChatMessage]]
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentCapturingMessagesWithSkills skillsCfg captured answers chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemorySkillsAndTypstAndCapture
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    skillsCfg
    rendered
    (Just captured)
    answers
    chatMock
    action

runAgentWithTypst
  :: IORef.IORef [Text]
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithTypst rendered answers chatMock action =
  runAgentWithMemoryAndTypstAndCapture
    (MemoryStore.MemoryConfig "/tmp/cosmobot-agent-spec-unused")
    rendered
    Nothing
    answers
    chatMock
    action

runAgentWithMemory
  :: MemoryStore.MemoryConfig
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithMemory memoryCfg answers chatMock action = do
  rendered <- IORef.newIORef ([] :: [Text])
  runAgentWithMemoryAndTypst memoryCfg rendered answers chatMock action

runAgentWithMemoryAndTypst
  :: MemoryStore.MemoryConfig
  -> IORef.IORef [Text]
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithMemoryAndTypst memoryCfg rendered answers chatMock action = do
  runAgentWithMemoryAndTypstAndCapture memoryCfg rendered Nothing answers chatMock action

runAgentWithMemoryAndTypstAndCapture
  :: MemoryStore.MemoryConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithMemoryAndTypstAndCapture memoryCfg rendered captured answers chatMock action = do
  runAgentWithMemorySkillsAndTypstAndCapture memoryCfg defaultTestSkillsConfig rendered captured answers chatMock action

runAgentWithMemorySkillsAndTypstAndCapture
  :: MemoryStore.MemoryConfig
  -> SkillsStore.SkillsConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithMemorySkillsAndTypstAndCapture memoryCfg skillsCfg rendered captured answers chatMock action = do
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEdit
    memoryCfg
    skillsCfg
    rendered
    captured
    answers
    chatMock
    (\_ _ -> pure "unused image answer")
    (\_ _ _ _ -> pure "unused image edit answer")
    action

runAgentWithMemorySkillsAndTypstAndCaptureAndImageEdit
  :: MemoryStore.MemoryConfig
  -> SkillsStore.SkillsConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> (LLM.ImageRequestOptions -> Text -> [Text] -> Maybe Text -> IO Text)
  -> Eff AgentStack a
  -> IO a
runAgentWithMemorySkillsAndTypstAndCaptureAndImageEdit memoryCfg skillsCfg rendered captured answers chatMock imageEdit action = do
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    memoryCfg
    skillsCfg
    rendered
    captured
    answers
    chatMock
    Nothing
    (\_ _ -> pure "unused image answer")
    imageEdit
    action

runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEdit
  :: MemoryStore.MemoryConfig
  -> SkillsStore.SkillsConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> (LLM.ImageRequestOptions -> [LLM.ChatMessage] -> IO Text)
  -> (LLM.ImageRequestOptions -> Text -> [Text] -> Maybe Text -> IO Text)
  -> Eff AgentStack a
  -> IO a
runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEdit memoryCfg skillsCfg rendered captured answers chatMock imageGenerate imageEdit action = do
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    memoryCfg
    skillsCfg
    rendered
    captured
    answers
    chatMock
    Nothing
    imageGenerate
    imageEdit
    action

runAgentWithMemorySkillsAndTypstAndCaptureAndImageEditAndReferenced
  :: MemoryStore.MemoryConfig
  -> SkillsStore.SkillsConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Maybe ReferencedMessage
  -> (LLM.ImageRequestOptions -> Text -> [Text] -> Maybe Text -> IO Text)
  -> Eff AgentStack a
  -> IO a
runAgentWithMemorySkillsAndTypstAndCaptureAndImageEditAndReferenced memoryCfg skillsCfg rendered captured answers chatMock referencedMessage imageEdit action = do
  runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
    memoryCfg
    skillsCfg
    rendered
    captured
    answers
    chatMock
    referencedMessage
    (\_ _ -> pure "unused image answer")
    imageEdit
    action

runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced
  :: MemoryStore.MemoryConfig
  -> SkillsStore.SkillsConfig
  -> IORef.IORef [Text]
  -> Maybe (IORef.IORef [[LLM.ChatMessage]])
  -> IORef.IORef [LLM.ChatAnswer]
  -> ChatMock
  -> Maybe ReferencedMessage
  -> (LLM.ImageRequestOptions -> [LLM.ChatMessage] -> IO Text)
  -> (LLM.ImageRequestOptions -> Text -> [Text] -> Maybe Text -> IO Text)
  -> Eff AgentStack a
  -> IO a
runAgentWithMemorySkillsAndTypstAndCaptureAndImageGenerateAndEditAndReferenced requestedMemoryCfg skillsCfg rendered captured answers chatMock referencedMessage imageGenerate imageEdit action =
  withIsolatedMemoryConfig requestedMemoryCfg \memoryCfg -> do
  let runStack =
        runFileSystem
          . runProcess
          . runTimeout
          . runConcurrent
          . runFail
          . runPrim
          . runTestLog
          . StorageSQLite.runStorageSQLitePath ":memory:"
          . ConcurrencyManager.runConcurrencyManager
          . EffectfulResource.runResource
          . ResourceManager.runResourceManager
          . HTTP.runHTTP
          . TypstTest.runTypstWith (mockTypstRender rendered)
          . Scheduler.runScheduler
          . Memory.runMemory memoryCfg
          . Skills.runSkills skillsCfg
          . Media.runMediaPassthrough
          . LLMTest.runLLMWith
              (\messages -> do
                  lift $ captureMessages captured messages
                  S.yield "unused text stream answer"
                  pure "unused text stream answer")
              (\options messages -> do
                  lift $ captureMessages captured messages
                  answer <- liftIO (imageGenerate options messages)
                  S.yield answer
                  pure answer)
              (\options prompt imageRefs maskRef -> do
                  answer <- liftIO (imageEdit options prompt imageRefs maskRef)
                  S.yield answer
                  pure answer)
              (\_ messages -> do
                  lift $ captureMessages captured messages
                  S.yield "unused audio answer"
                  pure "unused audio answer")
              (\_ messages -> do
                  lift $ captureMessages captured messages
                  answer <- liftIO (popAnswer answers)
                  case answer of
                    LLM.ChatFinalAnswer{content} ->
                      S.yield content
                    LLM.ChatToolRequest{content}
                      | Text.null content -> pure ()
                      | otherwise -> S.yield content
                  pure answer)
          . ChatLog.runChatLog
          . runTestPlugin
          . Agent.runAgent
          . AgentAudit.runAgentAudit
          . Chat.runChatWith defaultAgentMockChatDriver
              { agentReply = mockReply chatMock
              , agentFetchMessage = \_ _ -> pure referencedMessage
              , agentUserAvatar = mockUserAvatar chatMock
          }
          . runTestMatrix
          . interpret (\_ (Telegram.TelegramCall _ _) -> pure Aeson.Null)
          . runTestACP
  result <-
    runEff (runStack action)
  either assertFailure pure result

runAgentWithStreamingAnswers
  :: IORef.IORef [StreamingAnswer]
  -> ChatMock
  -> Eff AgentStack a
  -> IO a
runAgentWithStreamingAnswers answers chatMock action = withMemoryTempDir \memoryDir -> do
  rendered <- IORef.newIORef ([] :: [Text])
  let runStack =
        runFileSystem
          . runProcess
          . runTimeout
          . runConcurrent
          . runFail
          . runPrim
          . runTestLog
          . StorageSQLite.runStorageSQLitePath ":memory:"
          . ConcurrencyManager.runConcurrencyManager
          . EffectfulResource.runResource
          . ResourceManager.runResourceManager
          . HTTP.runHTTP
          . TypstTest.runTypstWith (mockTypstRender rendered)
          . Scheduler.runScheduler
          . Memory.runMemory (MemoryStore.MemoryConfig memoryDir)
          . Skills.runSkills defaultTestSkillsConfig
          . Media.runMediaPassthrough
          . LLMTest.runLLMWith
              (\_ -> S.yield "unused text stream answer" $> "unused text stream answer")
              (\_ _ -> S.yield "unused image answer" $> "unused image answer")
              (\_ _ _ _ -> S.yield "unused image edit answer" $> "unused image edit answer")
              (\_ _ -> S.yield "unused audio answer" $> "unused audio answer")
              (\_ _ -> do
                  streamingAnswer <- liftIO (popStreamingAnswer answers)
                  traverse_ S.yield streamingAnswer.chunks
                  pure streamingAnswer.answer)
          . ChatLog.runChatLog
          . runTestPlugin
          . Agent.runAgent
          . AgentAudit.runAgentAudit
          . Chat.runChatWith defaultAgentMockChatDriver
              { agentReply = mockReply chatMock
              , agentUserAvatar = mockUserAvatar chatMock
              }
          . runTestMatrix
          . interpret (\_ (Telegram.TelegramCall _ _) -> pure Aeson.Null)
          . runTestACP
  result <-
    runEff (runStack action)
  either assertFailure pure result

defaultTestSkillsConfig :: SkillsStore.SkillsConfig
defaultTestSkillsConfig =
  SkillsStore.SkillsConfig "/tmp/cosmobot-agent-spec-unused-skills"

testMemoryCommitMessage :: Text -> MemoryStore.MemoryCommitMessage
testMemoryCommitMessage = either error id . MemoryStore.memoryCommitMessage

captureMessages :: IOE :> es => Maybe (IORef.IORef [[LLM.ChatMessage]]) -> [LLM.ChatMessage] -> Eff es ()
captureMessages captured messages =
  traverse_ (\ref -> liftIO $ IORef.modifyIORef' ref (<> [messages])) captured

mockTypstRender :: IOE :> es => IORef.IORef [Text] -> TypstTypes.TypstOutputFormat -> Text -> (FilePath -> Eff es r) -> Eff es r
mockTypstRender rendered _format source action = do
  liftIO $ IORef.modifyIORef' rendered (<> [source])
  action "/tmp/cosmobot-agent-spec-typst.png"

runTestLog :: IOE :> es => Eff (KatipE : Clock.Clock : es) a -> Eff es a
runTestLog action = Clock.runClock $ startKatipE "agent-spec" "test" action

runTestACP :: Eff (ACP.ACP : es) a -> Eff es a
runTestACP =
  interpret \_ -> \case
    ACP.ReadClientFile{} ->
      pure (Left "ACP client file test interpreter is not configured.")
    ACP.WriteClientFile{} ->
      pure (Left "ACP client file test interpreter is not configured.")
    ACP.CreateClientTerminal{} ->
      pure (Left "ACP client terminal test interpreter is not configured.")
    ACP.ReadClientTerminalOutput{} ->
      pure (Left "ACP client terminal test interpreter is not configured.")
    ACP.WaitForClientTerminalExit{} ->
      pure (Left "ACP client terminal test interpreter is not configured.")
    ACP.KillClientTerminal{} ->
      pure (Left "ACP client terminal test interpreter is not configured.")
    ACP.ReleaseClientTerminal{} ->
      pure (Left "ACP client terminal test interpreter is not configured.")

runTestPlugin :: Eff (Plugin.Plugin : es) a -> Eff es a
runTestPlugin = interpret \_ -> \case
  Plugin.Statuses -> pure []
  Plugin.Load _ -> pure (Left "plugin test interpreter is not configured")
  Plugin.Unload _ -> pure (Left "plugin test interpreter is not configured")
  Plugin.Reload _ -> pure (Left "plugin test interpreter is not configured")
  Plugin.DispatchRoute _ -> pure Nothing
  Plugin.HelpEntries _ -> pure []
  Plugin.ToolSnapshot -> pure []
  Plugin.InvokeTool _ _ _ -> pure (Plugin.ToolInvocationFailure Plugin.TransientInvocation "unavailable" "plugin test interpreter is not configured")

popAnswer :: IORef.IORef [LLM.ChatAnswer] -> IO LLM.ChatAnswer
popAnswer answers =
  IORef.atomicModifyIORef' answers \case
    [] ->
      ([], chatAnswer "unexpected extra LLM call" [])
    answer : rest ->
      (rest, answer)

popSteering :: a -> IORef.IORef [a] -> IO a
popSteering fallback values =
  IORef.atomicModifyIORef' values \case
    [] ->
      ([], fallback)
    value : rest ->
      (rest, value)

popStreamingAnswer :: IORef.IORef [StreamingAnswer] -> IO StreamingAnswer
popStreamingAnswer answers =
  IORef.atomicModifyIORef' answers \case
    [] ->
      ([], StreamingAnswer{chunks = ["unexpected extra LLM call"], answer = chatAnswer "unexpected extra LLM call" []})
    answer : rest ->
      (rest, answer)

chatAnswer :: Text -> [LLM.ToolCall] -> LLM.ChatAnswer
chatAnswer content calls =
  LLM.chatAnswer content calls

chatAnswerWithUsage :: LLM.TokenUsage -> Text -> [LLM.ToolCall] -> LLM.ChatAnswer
chatAnswerWithUsage usage content calls =
  LLM.withChatAnswerTokenUsage (Just usage) (chatAnswer content calls)

highTokenUsage :: LLM.TokenUsage
highTokenUsage =
  LLM.TokenUsage
    { promptTokens = 900
    , completionTokens = 200
    , totalTokens = 1100
    , cachedPromptTokens = Just 600
    }

hasHighTokenUsage :: AgentAudit.AgentAuditRecord -> Bool
hasHighTokenUsage record =
  case record.event of
    AgentAudit.ModelTurnFinished{tokenUsage = Just usage} ->
      usage.totalTokens == highTokenUsage.totalTokens &&
        usage.promptTokens == highTokenUsage.promptTokens &&
        usage.completionTokens == highTokenUsage.completionTokens
    _ ->
      False

toolCall :: Text -> Text -> Aeson.Value -> LLM.ToolCall
toolCall callId name arguments =
  LLM.ToolCall
    { id = callId
    , name = name
    , arguments = jsonText arguments
    }

encodedToolParameters :: BotTool (Eff es) -> Eff es Text
encodedToolParameters definition = do
  schema <- AgentTool.resolveToolSchema definition agentContext (startWithUser "") 0
  pure . TextEncoding.decodeUtf8 . LazyByteString.toStrict . Aeson.encode $
    maybe Aeson.Null (.parameters) schema

agentContext :: Agent.Context
agentContext =
  Agent.Context
    { message = testMessage
    , input = inputWithImages testMessage.text testMessage.imageUrls
    , superuser = False
    , systemContext = ""
    , askCommand = "!ask"
    , toolConfig = Agent.defaultToolConfig
    }

superuserContext :: Agent.Context
superuserContext =
  agentContext{Agent.superuser = True}

testToolCallMetadata :: Agent.ToolCallMetadata
testToolCallMetadata =
  Agent.ToolCallMetadata{agentRunId = "agent-test", originRunId = "agent-test", resourceOwner = Nothing}

startTestRuntime
  :: (Chat.Chat :> es, Concurrent :> es, IOE :> es)
  => Int
  -> Agent.Context
  -> [BotTool (Eff es)]
  -> Eff es (BotRuntime context (Eff es))
startTestRuntime =
  Agent.startRuntime

runTestAgent
  :: Int
  -> Agent.Context
  -> [BotTool (Eff AgentStack)]
  -> Transcript
  -> Eff AgentStack (Text, Transcript)
runTestAgent maxTurns context tools transcript = do
  runtime <- startTestRuntime maxTurns context tools
  timings <- ToolTiming.newToolTimings
  let configured = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 runtime
  outputs S.:> result <- S.toList (Agent.agentStream configured transcript)
  pure (agentOutputText outputs, result.transcript)

runTestAgentStreaming
  :: Int
  -> Agent.Context
  -> [BotTool (Eff AgentStack)]
  -> Transcript
  -> Stream (Of Agent.Output) (Eff AgentStack) Transcript
runTestAgentStreaming maxTurns context tools transcript = do
  runtime <- lift (startTestRuntime maxTurns context tools)
  timings <- lift ToolTiming.newToolTimings
  let configured = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 runtime
  result <- Agent.agentStream configured transcript
  pure result.transcript

runAgentWithToolMessageCapture
  :: Int
  -> Agent.Context
  -> [BotTool (Eff AgentStack)]
  -> Transcript
  -> IORef.IORef [Text]
  -> IORef.IORef [Maybe MessageId]
  -> Eff AgentStack (Text, Transcript)
runAgentWithToolMessageCapture maxTurns context tools transcript recorded remembered = do
  agentRun <- startTestRuntime maxTurns context tools
  timings <- ToolTiming.newToolTimings
  let configured = Agent.defaultRuntime timings AgentAudit.agentAuditObserver 1000000 agentRun
  let sink = Agent.ToolEmittedMessageSink \messageId ->
        liftIO $ IORef.modifyIORef' remembered (<> [messageId])
      program =
        ( Agent.withRecordingToolSelfMessages \_ body _ ->
            liftIO $ IORef.modifyIORef' recorded (<> [body])
        )
          . Agent.withLinkingToolEmittedMessagesToThread sink
          $ configured
  outputs S.:> result <- S.toList (Agent.agentStream program transcript)
  pure (agentOutputText outputs, result.transcript)

runTestMatrix :: Eff (Matrix.Matrix : es) a -> Eff es a
runTestMatrix =
  interpret \_ -> \case
    Matrix.MatrixUploadFile _ _ _ -> pure "mxc://example.org/test"
    Matrix.MatrixClientCall _ ->
      pure Aeson.Null

agentOutputText :: [Agent.Output] -> Text
agentOutputText =
  Text.strip . foldMap \case
    Agent.ContentDelta chunk ->
      chunk
    Agent.ToolCallNotification{} ->
      ""
    Agent.ReplyBoundary ->
      ""

assertElem :: (Eq a, Show a) => a -> [a] -> Assertion
assertElem expected actual =
  assertBool [i|expected #{show expected :: String} in #{show actual :: String}|] (expected `elem` actual)

mockReply :: IOE :> es => ChatMock -> IncomingMessage -> Text -> Eff es (Either Text MessageId)
mockReply ChatMock{replies, replyId} _ body = do
  traverse_ (\ref -> liftIO $ IORef.modifyIORef' ref (<> [body])) replies
  pure (maybe (Left "mock reply did not produce a message id") Right replyId)

recordReply :: IOE :> es => IORef.IORef [(Maybe MessageId, Text)] -> IORef.IORef Integer -> IncomingMessage -> Text -> Eff es (Either Text MessageId)
recordReply replies nextReplyId message body = do
  liftIO $ IORef.modifyIORef' replies (<> [(message.messageId, body)])
  liftIO $ IORef.atomicModifyIORef' nextReplyId \replyId ->
    (replyId + 1, Right (integerMessageId replyId))

recordEdit :: IOE :> es => IORef.IORef [(MessageId, Text)] -> IncomingMessage -> MessageId -> Text -> Eff es Bool
recordEdit edits _ messageId body = do
  liftIO $ IORef.modifyIORef' edits (<> [(messageId, body)])
  pure True

runMediaNormalizingRefs :: Eff (Media.Media : es) a -> Eff es a
runMediaNormalizingRefs =
  interpret \_ -> \case
    Media.StoreMediaObject mediaObject ->
      pure (Just ("media:stored:" <> mediaObject.mimeType))
    Media.StoreMediaObjectFromSource sourceRef _ ->
      pure (Just ("media:" <> sourceRef))
    Media.MediaRefForSource sourceRef ->
      pure (Just ("media:" <> sourceRef))
    Media.GetMediaCacheEntry _ ->
      pure Nothing
    Media.DeleteMediaFile _ ->
      pure False
    Media.GetMediaFileInfo _ ->
      pure Nothing
    Media.ListMediaFiles ->
      pure []
    Media.ListMediaEntries _ ->
      pure []
    Media.SearchMediaEntries _ ->
      pure []
    Media.GetMediaCacheStats ->
      pure Media.MediaCacheStats{files = 0, totalBytes = 0, sources = 0, platformRefs = 0, platformAssociations = 0, mimeTypes = [], platforms = []}
    Media.GcMediaCache _ _ ->
      pure 0
    Media.NormalizeMediaRef ref ->
      pure ("media:" <> ref)
    Media.PublicMediaRef ref ->
      pure ref
    Media.LocalMediaPath _ ->
      pure Nothing
    Media.PlatformMediaRef _ _ _ ->
      pure Nothing
    Media.StorePlatformMediaRef _ _ _ _ ->
      pure ()
    Media.RecordMediaPlatform _ _ ->
      pure ()
    Media.RecordMediaSourceKind _ _ ->
      pure ()

runMediaLeavingRefs :: Eff (Media.Media : es) a -> Eff es a
runMediaLeavingRefs =
  interpret \_ -> \case
    Media.StoreMediaObject _ ->
      pure Nothing
    Media.StoreMediaObjectFromSource _ _ ->
      pure Nothing
    Media.MediaRefForSource _ ->
      pure Nothing
    Media.GetMediaCacheEntry _ ->
      pure Nothing
    Media.DeleteMediaFile _ ->
      pure False
    Media.GetMediaFileInfo _ ->
      pure Nothing
    Media.ListMediaFiles ->
      pure []
    Media.ListMediaEntries _ ->
      pure []
    Media.SearchMediaEntries _ ->
      pure []
    Media.GetMediaCacheStats ->
      pure Media.MediaCacheStats{files = 0, totalBytes = 0, sources = 0, platformRefs = 0, platformAssociations = 0, mimeTypes = [], platforms = []}
    Media.GcMediaCache _ _ ->
      pure 0
    Media.NormalizeMediaRef ref ->
      pure ref
    Media.PublicMediaRef ref ->
      pure ref
    Media.LocalMediaPath _ ->
      pure Nothing
    Media.PlatformMediaRef _ _ _ ->
      pure Nothing
    Media.StorePlatformMediaRef _ _ _ _ ->
      pure ()
    Media.RecordMediaPlatform _ _ ->
      pure ()
    Media.RecordMediaSourceKind _ _ ->
      pure ()

mockUserAvatar :: ChatMock -> IncomingMessage -> Text -> Eff es (Maybe Aeson.Value)
mockUserAvatar ChatMock{userAvatar} _ _ =
  pure userAvatar

testMessage :: IncomingMessage
testMessage =
  IncomingMessage
    { eventKind = IncomingMessageCreated
    , replyQuote = Nothing
    , timestamp = Nothing
    , platform = PlatformTelegram
    , kind = ChatPrivate
    , chatId = Just "100"
    , chatAliases = []
    , chatDisplayName = Nothing
    , digest = emptyMessageDigest
    , senderId = Just "200"
    , senderUsername = Just "alice"
    , senderDisplayName = Nothing
    , senderGlobalDisplayName = Nothing
    , messageId = Just "300"
    , replyToMessageId = Nothing
    , mentions = []
    , mentionUsernames = []
    , imageUrls = []
    , files = []
    , text = "!ask"
    , raw = Aeson.Null
    }

askHandlerConfig :: AskHandlerConfig
askHandlerConfig =
  AskHandlerConfig
    { name = Just "krkr"
    , command = "!ask"
    , drawCommand = "!draw"
    , systemPrompt = "base system prompt"
    , agentMaxTurns = 4
    , contextStrategy = AgentTypes.ContextCompaction
    , contextCompactionThresholdKTokens = 1000
    , botIds = [(PlatformQQ, "20002")]
    }

consoleHandlerConfig :: ConsoleHandlerConfig
consoleHandlerConfig =
  ConsoleHandlerConfig
    { systemPrompt = "console system prompt"
    , agentMaxTurns = 4
    , contextStrategy = AgentTypes.ContextCompaction
    , contextCompactionThresholdKTokens = 1000
    }

askHandlerMessage :: IncomingMessage
askHandlerMessage =
  IncomingMessage
    { eventKind = IncomingMessageCreated
    , replyQuote = Nothing
    , timestamp = Nothing
    , platform = PlatformQQ
    , kind = ChatGroup
    , chatId = Just "90001"
    , chatAliases = []
    , chatDisplayName = Nothing
    , digest = emptyMessageDigest
        { chatIsAllowed = True
        , senderIsAllowed = True
        , senderIsSuperuser = True
        }
    , senderId = Just "20001"
    , senderUsername = Nothing
    , senderDisplayName = Nothing
    , senderGlobalDisplayName = Nothing
    , messageId = Just "80001"
    , replyToMessageId = Nothing
    , mentions = []
    , mentionUsernames = []
    , imageUrls = []
    , files = []
    , text = "krkr 看下我的头像"
    , raw = Aeson.Null
    }

jsonText :: Aeson.ToJSON a => a -> Text
jsonText =
  decodeUtf8 . toStrict . Aeson.encode

streamPayload :: Aeson.Value -> Aeson.Value
streamPayload delta =
  Aeson.object
    [ "choices" Aeson..=
        [ Aeson.object
            [ "delta" Aeson..= delta
            ]
        ]
    ]

waitUntil :: (Concurrent :> es, IOE :> es) => Eff es Bool -> Eff es ()
waitUntil predicate =
  go (50 :: Int)
  where
    go 0 =
      liftIO $ assertFailure "timed out waiting for condition"
    go remaining = do
      done <- predicate
      unless done do
        threadDelay 20_000
        go (remaining - 1)

runAskHandlersAndWait
  :: Agent.ToolConfig
  -> AskHandlerConfig
  -> ThreadStore
  -> IncomingMessage
  -> Eff AgentStack ()
runAskHandlersAndWait toolConfig config threads message = do
  before <- Concurrency.list
  runHandlers (askHandlers toolConfig AgentTools.defaultTools config threads) message
  snapshotAfter <- Concurrency.list
  let existingIds = (.id) <$> before.entries
      started = filter ((`notElem` existingIds) . (.id)) snapshotAfter.entries
  when (null started) (liftIO $ assertFailure "ask handler did not start background work")
  for_ started (Concurrency.await . Concurrency.Handle . (.id))


testDeepSeekResults :: IO ()
testDeepSeekResults = do
  let parse = AesonTypes.parseEither WebTools.parseDeepSeekResults
      result = Aeson.object
        [ "title" Aeson..= ("Title" :: Text)
        , "url" Aeson..= ("https://example.test" :: Text)
        , "snippet" Aeson..= ("Short UI snippet" :: Text)
        , "summary" Aeson..= ("Long model summary" :: Text)
        ]
  parse (Aeson.object ["results" Aeson..= [result]]) @?= Right
    [Aeson.object
      [ "title" Aeson..= ("Title" :: Text)
      , "url" Aeson..= ("https://example.test" :: Text)
      , "snippet" Aeson..= ("Long model summary" :: Text)
      ]]
  parse (Aeson.object ["results" Aeson..= ([] :: [Aeson.Value])]) @?= Right []
  for_ [Aeson.object [], Aeson.object ["results" Aeson..= [Aeson.object []]]] \bad ->
    case parse bad of
      Left _ -> pure ()
      Right value -> assertFailure [i|accepted malformed response: #{value}|]

testDeepSeekQueryLimit :: IO ()
testDeepSeekQueryLimit =
  for_ [("界", 128), ("界", 129), ("😀", 128), ("😀", 129)] \(character, count) -> do
    let context = agentContext
          { Agent.toolConfig = Agent.defaultToolConfig
              { Agent.webSearchEnable = True
              , Agent.webSearchApi = Agent.WebSearchDeepSeek
              }
          }
    outcome <- runEff . trySync
      . interpret @HTTP.HTTP (\_ _ -> error "unexpected HTTP request")
      $ do
        runner <- AgentTool.startTool WebTools.webSearchTool context
        runner testToolCallMetadata
          (Aeson.object ["query" Aeson..= ("  " <> Text.replicate count character <> "  ")])
    case outcome of
      Left err -> do
        count @?= 128
        assertBool "valid query reaches missing-key check"
          (Text.isInfixOf "deepseek_api_key" (toText (displayException err)))
      Right result -> do
        count @?= 129
        assertBool "oversized query is an argument failure"
          (Text.isInfixOf "128 Unicode characters" (AgentTypes.toolResultContent result))

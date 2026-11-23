{-|
Module      : Bot.Agent.Middleware.Typing
Description : Agent typing notification middleware
Stability   : experimental
-}

module Bot.Agent.Middleware.Typing
  ( withTypingNotification
  )
where

import Bot.Agent.Types (BotRuntime)
import Bot.Agent.Core
import Bot.Agent.Types (Context (..))
import Bot.Core.Message (IncomingMessage (..))
import qualified Bot.Effect.Chat as Chat
import qualified Bot.Effect.Concurrency as Concurrency
import Bot.Prelude
import qualified Bot.Util.Stream as StreamUtil
import qualified Effectful.Resource as Resource

withTypingNotification
  :: (Chat.Chat :> es, Concurrency.Concurrency :> es, KatipE :> es, Resource.Resource :> es)
  => BotRuntime context (Eff es)
  -> BotRuntime context (Eff es)
withTypingNotification program =
  program
    { aroundAgentRun = \context action ->
        withTypingScope message program.runId (program.aroundAgentRun context action)
    }
  where
    message =
      program.context.message

withTypingScope
  :: (Chat.Chat :> es, Concurrency.Concurrency :> es, KatipE :> es, Resource.Resource :> es)
  => IncomingMessage
  -> Text
  -> Stream (Of Output) (Eff es) Result
  -> Stream (Of Output) (Eff es) Result
withTypingScope message runId stream = do
  StreamUtil.bracketStream
    (Concurrency.fork "agent.typing" (typingNotificationLoop message runId))
    (\worker -> cancelAndAwaitTyping worker >> safeSetTyping message runId Nothing)
    \_ -> stream

cancelAndAwaitTyping :: Concurrency.Concurrency :> es => Concurrency.Handle -> Eff es ()
cancelAndAwaitTyping typingHandle = do
  void (Concurrency.cancel typingHandle.handleId)
  Concurrency.await typingHandle

typingNotificationLoop
  :: (Chat.Chat :> es, Concurrency.Concurrency :> es, KatipE :> es)
  => IncomingMessage
  -> Text
  -> Eff es ()
typingNotificationLoop message runId = do
  safeSetTyping message runId (Just typingNotificationTimeoutMillis)
  Concurrency.sleepMicroseconds typingNotificationRefreshMicroseconds
  typingNotificationLoop message runId

safeSetTyping
  :: (Chat.Chat :> es, KatipE :> es)
  => IncomingMessage
  -> Text
  -> Maybe Int
  -> Eff es ()
safeSetTyping message runId timeoutMillis =
  Chat.setRunTyping message runId timeoutMillis
    `catchSync` \err -> do
      let platform = message.platform
          chatId = message.chatId
          chatAliases = message.chatAliases
      $(logWarning) [i|Typing notification failed: platform=#{platform} chat_id=#{chatId} chat_aliases=#{chatAliases} error=#{displayException err}|]

typingNotificationTimeoutMillis :: Int
typingNotificationTimeoutMillis =
  30000

typingNotificationRefreshMicroseconds :: Int
typingNotificationRefreshMicroseconds =
  4 * 1000000

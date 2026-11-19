module Bot.Agent.Middleware.ToolTiming
  ( ToolTimings
  , newToolTimings
  , withToolTiming
  )
where

import Bot.Agent.Core
import Bot.Agent.Middleware.ToolResultCompaction (withToolElapsedTime)
import Bot.Agent.Types (BotRuntime)
import Bot.Core.Transcript
import qualified Bot.Effect.LLM as LLM
import Bot.Prelude
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Effectful.Concurrent.MVar as MVar

newtype ToolTimings = ToolTimings (MVar.MVar (Map.Map (Int, Text) Word64))

-- Each agent run owns its timing state.
newToolTimings :: Concurrent :> es => Eff es ToolTimings
newToolTimings = ToolTimings <$> MVar.newMVar Map.empty

withToolTiming
  :: Concurrent :> es
  => Eff es Word64
  -> ToolTimings
  -> BotRuntime context (Eff es)
  -> BotRuntime context (Eff es)
withToolTiming clock (ToolTimings completed) runtime@Runtime{aroundToolTurn = toolTurn} =
  let timed turn call action = do
        started <- clock
        result <- action
        finished <- clock
        MVar.modifyMVar_ completed $ pure . Map.insert (turn, call.id) (finished - started)
        pure result
      project durations prefixLength (Transcript messages) =
        Transcript $ Seq.take prefixLength messages
          <> fmap (annotate durations) (Seq.drop prefixLength messages)
      annotate durations message@LLM.ChatMessage{}
        | message.role == "tool"
        , Just callId <- message.toolCallId
        , Just elapsed <- Map.lookup callId durations
        , Just (LLM.TextContent body) <- message.content =
            LLM.ChatMessage
              { role = message.role
              , content = Just (LLM.TextContent (withToolElapsedTime elapsed body))
              , toolCalls = message.toolCalls
              , toolCallId = message.toolCallId
              , providerState = message.providerState
              }
        | otherwise = message
  in runtime
    { aroundToolCall = \turn call context action ->
        timed turn call (runtime.aroundToolCall turn call context action)
    , aroundControlCall = \turn call context action ->
        timed turn call (runtime.aroundControlCall turn call context action)
    , aroundToolTurn = \context request action -> toolTurn context request do
        (nextState, result) <- action
        timings <- MVar.swapMVar completed Map.empty
        let durations = Map.fromList
              [ (call.id, elapsed)
              | call <- toList request.toolCalls
              , Just elapsed <- [Map.lookup (request.agentState.turn, call.id) timings]
              ]
            prefixLength = Seq.length request.answered.messages
            transcript = project durations prefixLength nextState.transcript
            nextModelTranscript = project durations prefixLength <$> nextState.nextModelTranscript
        pure (nextState{transcript, nextModelTranscript}, result)
    }

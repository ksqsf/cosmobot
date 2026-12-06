{-|
Module      : Bot.Util.Stream
Description : Small stream helpers
Stability   : experimental
-}

module Bot.Util.Stream
  ( bracketStream
  , mergeStreams
  , streamFinally
  )
where

import Bot.Util.StreamLifetime (bracketStream, streamFinally)
import Bot.Prelude hiding (state)
import qualified Bot.Effect.Concurrency as Concurrency
import qualified Effectful.Concurrent.STM as STM
import qualified Effectful.Resource as Resource
import qualified Streaming as S
import qualified Streaming.Prelude as S

-- | Merge several streams into one stream through a bounded FIFO queue.
--
-- The @streaming-concurrency@ package provides @Streaming.Concurrent@ with a
-- similar @withMergedStreams@ helper, but its current Hackage release depends
-- on older @streaming-with@ / @streaming-bytestring@ bounds that do not solve
-- with this project's GHC 9.10 toolchain. Keep this small local version until
-- that dependency chain is usable here.
mergeStreams
  :: (KatipE :> es, Concurrency.Concurrency :> es, Concurrent :> es, Resource.Resource :> es)
  => [Stream (Of a) (Eff es) ()]
  -> Stream (Of a) (Eff es) ()
mergeStreams streams = do
  queue <- S.lift (STM.newTBQueueIO streamQueueCapacity)
  state <- S.lift (STM.newTVarIO (MergeState (length streams) 0 Nothing))
  bracketStream
    (startPumps queue state (zip [(1 :: Int)..] streams))
    (traverse_ cancelAndAwaitPump)
    (\_ -> readMerged (length streams) queue state)
  where
    startPumps _ _ [] = pure []
    startPumps queue state ((index, stream) : rest) = do
      worker <- Concurrency.fork [i|stream.merge.#{index}|] (pump queue state stream)
      ((worker :) <$> startPumps queue state rest) `onException` cancelAndAwaitPump worker

streamQueueCapacity :: Natural
streamQueueCapacity =
  1024

data MergeState = MergeState
  { remaining :: !Int
  , failures :: !Int
  , lastFailure :: !(Maybe SomeException)
  }

readMerged
  :: (KatipE :> es, Concurrent :> es)
  => Int
  -> STM.TBQueue a
  -> STM.TVar MergeState
  -> Stream (Of a) (Eff es) ()
readMerged streamCount queue state = do
  next <- S.lift $ STM.atomically $
    (Right <$> STM.readTBQueue queue) `STM.orElse` do
      mergeState <- STM.readTVar state
      STM.check (mergeState.remaining == 0)
      pure (Left mergeState)
  case next of
    Right item -> S.yield item >> readMerged streamCount queue state
    Left mergeState -> finishMerged mergeState
  where
    finishMerged mergeState
      | mergeState.failures == streamCount
      , Just err <- mergeState.lastFailure = do
          S.lift ($(logWarning) [i|All merged stream inputs failed: #{show err :: String}|])
          S.lift (throwIO err)
      | otherwise =
          pure ()

cancelAndAwaitPump :: Concurrency.Concurrency :> es => Concurrency.Handle -> Eff es ()
cancelAndAwaitPump pumpHandle = do
  void (Concurrency.cancel pumpHandle.handleId)
  Concurrency.await pumpHandle

pump
  :: (KatipE :> es, Concurrent :> es)
  => STM.TBQueue a
  -> STM.TVar MergeState
  -> Stream (Of a) (Eff es) ()
  -> Eff es ()
pump queue state stream =
  (S.mapM_ (\item -> STM.atomically (STM.writeTBQueue queue $! item)) stream
    `catchSync` \err -> do
      STM.atomically $ STM.modifyTVar' state \s ->
        s{failures = s.failures + 1, lastFailure = Just err}
      $(logError) [i|Merged stream input stopped: #{show err :: String}|])
    `finally` STM.atomically (STM.modifyTVar' state \s -> s{remaining = s.remaining - 1})

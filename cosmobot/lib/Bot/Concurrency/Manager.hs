{-|
Module      : Bot.Concurrency.Manager
Description : Queryable ownership model for concurrent work
Stability   : experimental
-}

module Bot.Concurrency.Manager
  ( runConcurrencyManager
  )
where

import qualified Bot.Effect.Concurrency as Concurrency
import Bot.Effect.Concurrency
import Bot.Prelude hiding (Handle)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Effectful.Concurrent.Async as Async
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import qualified Effectful.Concurrent.MVar as MVar

data ManagerState = ManagerState
  { nextIdRef :: !(IORef Id)
  , entriesRef :: !(IORef Entries)
  }

data Entries = Entries
  { closingReason :: !(Maybe SomeException)
  , runtimes :: !(Map Id EntryRuntime)
  , history :: !(Map Id Info)
  , historyOrder :: !(Map (UTCTime, Id) ())
  }

data EntryRuntime = EntryRuntime
  { info :: !Info
  , thread :: !(Async.Async ())
  , cancelLock :: !(MVar.MVar ())
  }

finishedTaskRetention :: NominalDiffTime
finishedTaskRetention = 12 * 60 * 60

runConcurrencyManager
  :: (KatipE :> es, IOE :> es, Prim :> es, Concurrent :> es)
  => Eff (Concurrency : es) a
  -> Eff es a
runConcurrencyManager =
  runConcurrencyManagerWithFailureObserver \label err ->
    $(logError) [i|Concurrency worker failed: label=#{label} error=#{displayException err}|]

runConcurrencyManagerWithFailureObserver
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => (Text -> SomeException -> Eff es ())
  -> Eff (Concurrency : es) a
  -> Eff es a
runConcurrencyManagerWithFailureObserver observeFailure inner = mask \restore -> do
  nextIdRef <- newIORef (Id 1)
  entriesRef <- newIORef Entries{closingReason = Nothing, runtimes = Map.empty, history = Map.empty, historyOrder = Map.empty}
  let managerState = ManagerState{nextIdRef, entriesRef}
      runInner = interpret (runConcurrencyOperation managerState observeFailure) inner
  try (restore runInner) >>= \case
    Right result -> do
      cancelAndAwaitAll managerState
      pure result
    Left err -> do
      cancelAndAwaitAllWith managerState err
      throwIO (err :: SomeException)

runConcurrencyOperation
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> (Text -> SomeException -> Eff es ())
  -> EffectHandler Concurrency es
runConcurrencyOperation managerState observeFailure localEnv operation =
  case operation of
    Concurrency.Fork label action ->
      localUnlift localEnv managedActionUnlift \unlift ->
        forkIn managerState observeFailure label (unlift action)
    Concurrency.ForkWithHandle label action ->
      localUnlift localEnv managedActionUnlift \unlift ->
        forkWithHandleIn managerState observeFailure label (unlift . action)
    Concurrency.Cancel handleId ->
      cancelIn managerState handleId
    Concurrency.Await workerHandle ->
      awaitIn managerState workerHandle
    Concurrency.AwaitAny workerHandles ->
      awaitAnyIn managerState workerHandles
    Concurrency.SleepMicroseconds microseconds ->
      threadDelay microseconds
    Concurrency.List ->
      listIn managerState
    Concurrency.Lookup handleId ->
      lookupIn managerState handleId

managedActionUnlift :: UnliftStrategy
managedActionUnlift =
  ConcUnlift Persistent (Limited 1)

forkIn
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> (Text -> SomeException -> Eff es ())
  -> Text
  -> Eff es ()
  -> Eff es Handle
forkIn managerState observeFailure label action =
  forkWithHandleIn managerState observeFailure label (const action)

forkWithHandleIn
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> (Text -> SomeException -> Eff es ())
  -> Text
  -> (Handle -> Eff es ())
  -> Eff es Handle
forkWithHandleIn managerState observeFailure label action = mask \restore -> do
  entryInfo <- newInfo managerState label
  let workerHandle = Handle{handleId = entryInfo.id}
  startGate <- MVar.newEmptyMVar
  cancelLock <- MVar.newMVar ()
  thread <- Async.async $
    restore (MVar.takeMVar startGate *> runAction managerState observeFailure entryInfo (action workerHandle))
      `finally` retireEntry managerState entryInfo.id
  let runtime = EntryRuntime
        { info = entryInfo
        , thread
        , cancelLock
        }
  (insertRuntime managerState runtime >> MVar.putMVar startGate ())
    `onException` Async.cancel thread
  pure workerHandle

runAction
  :: (IOE :> es, Prim :> es)
  => ManagerState
  -> (Text -> SomeException -> Eff es ())
  -> Info
  -> Eff es ()
  -> Eff es ()
runAction managerState observeFailure entryInfo action =
  trySync action >>= \case
    Right () ->
      void (finishEntry managerState entryInfo.id Completed)
    Left err -> do
      void (finishEntry managerState entryInfo.id (Failed (Text.pack (show err))))
      observeFailure entryInfo.label err

cancelIn
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> Id
  -> Eff es Bool
cancelIn managerState handleId = do
  runtime <- lookupRuntime managerState handleId
  case runtime of
    Nothing ->
      pure False
    Just entry -> do
      delivered <- deliverCancellation managerState entry (toException Async.AsyncCancelled)
      when delivered (void (Async.waitCatch entry.thread))
      pure delivered

deliverCancellation
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> EntryRuntime
  -> SomeException
  -> Eff es Bool
deliverCancellation managerState entry err =
  MVar.withMVar entry.cancelLock \_ -> mask_ do
    finishEntry managerState entry.info.id Cancelled >>= \case
      Nothing -> pure False
      Just previous -> do
        -- throwTo is interruptible even under mask; a failed delivery must not
        -- prevent another caller from cancelling. Await outside the lock.
        throwTo (Async.asyncThreadId entry.thread) err
          `onException` atomicModifyIORef' managerState.entriesRef (\entries ->
            (entries{runtimes = Map.adjust (\runtime -> runtime{info = previous}) previous.id entries.runtimes}, ()))
        pure True

awaitIn
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> Handle
  -> Eff es ()
awaitIn managerState workerHandle =
  liftMaybeThread managerState workerHandle.handleId >>= \case
    Nothing ->
      pure ()
    Just thread ->
      void (Async.waitCatch thread)

awaitAnyIn
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> NonEmpty Handle
  -> Eff es Handle
awaitAnyIn managerState workerHandles = do
  runtimes <- (.runtimes) <$> readIORef managerState.entriesRef
  case find (\worker -> Map.notMember worker.handleId runtimes) workerHandles of
    Just worker ->
      pure worker
    Nothing -> do
      let workers = [(worker, (runtimes Map.! worker.handleId).thread) | worker <- toList workerHandles]
      void (Async.waitAnyCatch (map snd workers))
      firstCompleted workers
  where
    firstCompleted ((worker, thread) : remaining) =
      Async.poll thread >>= \case
        Just _ -> pure worker
        Nothing -> firstCompleted remaining
    firstCompleted [] =
      error "awaitAny returned without a completed task"

listIn :: (IOE :> es, Prim :> es) => ManagerState -> Eff es Snapshot
listIn managerState = do
  pruneHistory managerState
  entries <- readIORef managerState.entriesRef
  pure $ Snapshot $ Map.elems (Map.map (.info) entries.runtimes <> entries.history)

lookupIn :: (IOE :> es, Prim :> es) => ManagerState -> Id -> Eff es (Maybe Info)
lookupIn managerState handleId = do
  pruneHistory managerState
  entries <- readIORef managerState.entriesRef
  pure $ ((.info) <$> Map.lookup handleId entries.runtimes) <|> Map.lookup handleId entries.history

newInfo
  :: (IOE :> es, Prim :> es)
  => ManagerState
  -> Text
  -> Eff es Info
newInfo managerState label = do
  handleId <- allocateId managerState
  startedAt <- liftIO getCurrentTime
  pure Info
    { id = handleId
    , label
    , status = Running
    , startedAt
    , finishedAt = Nothing
    }

allocateId :: Prim :> es => ManagerState -> Eff es Id
allocateId managerState =
  atomicModifyIORef' managerState.nextIdRef \(Id current) ->
    (Id (current + 1), Id current)

insertRuntime :: (Prim :> es, IOE :> es) => ManagerState -> EntryRuntime -> Eff es ()
insertRuntime managerState runtime = do
  rejected <- atomicModifyIORef' managerState.entriesRef \entries ->
    case entries.closingReason of
      Just err -> (entries, Just err)
      Nothing -> (entries{runtimes = Map.insert runtime.info.id runtime entries.runtimes}, Nothing)
  traverse_ throwIO rejected

lookupRuntime :: Prim :> es => ManagerState -> Id -> Eff es (Maybe EntryRuntime)
lookupRuntime managerState handleId =
  Map.lookup handleId . (.runtimes) <$> readIORef managerState.entriesRef

liftMaybeThread :: Prim :> es => ManagerState -> Id -> Eff es (Maybe (Async.Async ()))
liftMaybeThread managerState handleId = do
  runtime <- lookupRuntime managerState handleId
  pure ((.thread) <$> runtime)

finishEntry
  :: (IOE :> es, Prim :> es)
  => ManagerState
  -> Id
  -> Status
  -> Eff es (Maybe Info)
finishEntry managerState handleId status = do
  finishedAt <- liftIO getCurrentTime
  atomicModifyIORef' managerState.entriesRef \entries ->
    case Map.lookup handleId entries.runtimes of
      Just runtime | not (finished runtime.info) ->
        let updated = runtime{info = runtime.info{status, finishedAt = Just finishedAt}}
        in (entries{runtimes = Map.insert handleId updated entries.runtimes}, Just runtime.info)
      _ -> (entries, Nothing)

retireEntry
  :: (IOE :> es, Prim :> es)
  => ManagerState
  -> Id
  -> Eff es ()
retireEntry managerState handleId = do
  retiredAt <- liftIO getCurrentTime
  atomicModifyIORef' managerState.entriesRef \entries ->
    case Map.lookup handleId entries.runtimes of
      Nothing -> (entries, ())
      Just runtime ->
        let entryInfo
              | finished runtime.info = runtime.info
              | otherwise = runtime.info{status = Cancelled, finishedAt = Just retiredAt}
            updated = entries
              { runtimes = Map.delete handleId entries.runtimes
              , history = Map.insert handleId entryInfo entries.history
              , historyOrder = Map.insert (fromMaybe retiredAt entryInfo.finishedAt, handleId) () entries.historyOrder
              }
        in (pruneEntriesBefore (addUTCTime (negate finishedTaskRetention) retiredAt) updated, ())

pruneHistory :: (IOE :> es, Prim :> es) => ManagerState -> Eff es ()
pruneHistory managerState = do
  now <- liftIO getCurrentTime
  atomicModifyIORef' managerState.entriesRef \entries ->
    (pruneEntriesBefore (addUTCTime (negate finishedTaskRetention) now) entries, ())

pruneEntriesBefore :: UTCTime -> Entries -> Entries
pruneEntriesBefore cutoff entries =
  let (expired, retained) = Map.spanAntitone ((< cutoff) . fst) entries.historyOrder
  in entries
      { history = foldl' (flip Map.delete) entries.history (map (snd . fst) (Map.toList expired))
      , historyOrder = retained
      }

cancelAndAwaitAll :: (IOE :> es, Prim :> es, Concurrent :> es) => ManagerState -> Eff es ()
cancelAndAwaitAll managerState =
  cancelAndAwaitAllWith managerState (toException Async.AsyncCancelled)

cancelAndAwaitAllWith
  :: (IOE :> es, Prim :> es, Concurrent :> es)
  => ManagerState
  -> SomeException
  -> Eff es ()
cancelAndAwaitAllWith managerState err = do
  threads <- closeManager managerState err
  -- Cleanup can await another worker, so deliver to the live set concurrently.
  Async.mapConcurrently_ (\entry -> do
    void (deliverCancellation managerState entry err)
    void (Async.waitCatch entry.thread)) threads

closeManager :: Prim :> es => ManagerState -> SomeException -> Eff es [EntryRuntime]
closeManager managerState err =
  -- Registration must either precede this snapshot or fail before its gate opens.
  atomicModifyIORef' managerState.entriesRef \entries ->
    (entries{closingReason = Just err}, Map.elems entries.runtimes)

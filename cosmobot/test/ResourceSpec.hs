{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}

module Main (main) where

import qualified Bot.Agent as Agent
import qualified Bot.Agent.Core as AgentCore
import qualified Bot.Agent.Middleware.Python as PythonMiddleware
import qualified Bot.Agent.Middleware.Tools as AgentMiddleware
import qualified Bot.Agent.Tool as AgentTool
import qualified Bot.Agent.ToolRegistry as ToolRegistry
import qualified Bot.Agent.Tools.Meta as MetaTools
import Bot.Core.Transcript (Transcript (..), startWithUser)
import qualified Bot.Effect.LLM as LLM
import qualified Bot.LLM.Test as LLMTest
import qualified Streaming.Prelude as S

import qualified Bot.Concurrency.Manager as ConcurrencyManager
import qualified Bot.Agent.Program.Python as PythonProgram
import qualified Bot.Agent.Failure as AgentFailure
import qualified Bot.Agent.Tools.Python as PythonTools
import qualified Bot.Agent.Types as AgentTypes
import Bot.Core.Message
import qualified Bot.Effect.Concurrency as Concurrency
import qualified Bot.Effect.Resource as Resource
import qualified Bot.Effect.Storage as Storage
import Bot.Handler.Resource (removeResources, renderResources, resourceIds)
import qualified Bot.Effect.Clock as Clock
import qualified Bot.System.Clock as Clock
import qualified Bot.Agent.Middleware.ToolTiming as ToolTiming
import Bot.Prelude
import Bot.Util.Time (secondsToMicroseconds)
import qualified Bot.Resource as ResourceManager
import qualified Bot.Resource.Python as Python
import qualified Bot.Resource.Python.Protocol as PythonProtocol
import qualified Bot.Resource.Sandbox as Sandbox
import qualified Bot.Resource.Command as Command
import qualified Bot.Resource.Workspace as Workspace
import qualified Bot.Storage.SQLite as StorageSQLite
import qualified Bot.Storage.Resource as ResourceStorage
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Text as Text
import qualified Data.Text.Encoding as TextEncoding
import Data.Time (getCurrentTime)
import qualified Effectful.Concurrent.MVar as MVar
import qualified Effectful.Concurrent.Async as Async
import Effectful.Timeout (Timeout, runTimeout)
import qualified Effectful.Prim.IORef as IORef
import qualified Effectful.FileSystem as FileSystem
import qualified Effectful.Process as Process
import qualified Effectful.Process.Typed as TypedProcess
import qualified Paths_cosmobot as Paths
import qualified Data.Unique as Unique
import qualified Control.Exception as Exception
import qualified Database.Selda.Backend as SeldaBackend
import qualified Database.Selda.SQLite as SeldaSQLite
import qualified Network.Socket as Socket
import System.FilePath ((</>))
import System.Exit (ExitCode (..))
import Test.Tasty hiding (Timeout)
import Test.Tasty.HUnit

data TestObject = TestObject
  { label :: !Text
  , failDestroy :: !(IORef.IORef Bool)
  , destroyed :: !(MVar.MVar ())
  }

data OtherObject = OtherObject

data BlockingObject = BlockingObject
  { destroyStarted :: !(MVar.MVar ())
  , finishDestroy :: !(MVar.MVar ())
  }

data BlockingCreateObject = BlockingCreateObject

newtype PersistentObject = PersistentObject Text

newtype CountedPersistentObject = CountedPersistentObject (IORef.IORef Int)

instance Prim :> es => Resource.ResourceObject (Eff es) CountedPersistentObject where
  type CreationArgs CountedPersistentObject = IORef.IORef Int
  resourceTypeName _ = "CountedPersistent"
  resourcePersistence _ = Resource.PersistentResource
    { encodeResource = const "counted"
    , restoreResource = const (pure (Left "test object cannot be restored"))
    }
  createResourceObject Resource.Init{arguments} = pure (Right (CountedPersistentObject arguments))
  destroyResourceObject (CountedPersistentObject count) =
    IORef.modifyIORef' count (+ 1) $> Right ()
  describeResourceObject _ _ = pure "counted"
  probeResourceObject _ = pure (Right "healthy")

data PersistentInit = PersistentInit
  { label :: !Text
  , persistentTTLSeconds :: !(Maybe Int)
  }

data TestFailure = TestFailure
  deriving stock (Show)

instance Exception TestFailure

data TestInit = TestInit
  { label :: !Text
  , failDestroy :: !(IORef.IORef Bool)
  , destroyed :: !(MVar.MVar ())
  , ttlSeconds :: !(Maybe Int)
  }

instance (Prim :> es, Concurrent :> es) => Resource.ResourceObject (Eff es) TestObject where
  type CreationArgs TestObject = TestInit
  resourceTypeName _ = "Test"
  resourceTTLSeconds = Right . (.ttlSeconds)
  createResourceObject Resource.Init{arguments} = pure (Right TestObject
    { label = arguments.label
    , failDestroy = arguments.failDestroy
    , destroyed = arguments.destroyed
    })
  destroyResourceObject object = do
    failing <- IORef.readIORef object.failDestroy
    if failing
      then IORef.writeIORef object.failDestroy False $> Left "cleanup failed"
      else MVar.tryPutMVar object.destroyed () $> Right ()
  describeResourceObject object _ = pure object.label
  probeResourceObject _ = pure (Right "healthy")

instance Applicative m => Resource.ResourceObject m OtherObject where
  type CreationArgs OtherObject = ()
  resourceTypeName _ = "Other"
  resourceScope _ = Resource.ChatResource
  createResourceObject _ = pure (Right OtherObject)
  destroyResourceObject _ = pure (Right ())
  describeResourceObject _ _ = pure "other"
  probeResourceObject _ = pure (Right "healthy")

instance Concurrent :> es => Resource.ResourceObject (Eff es) BlockingObject where
  type CreationArgs BlockingObject = (MVar.MVar (), MVar.MVar ())
  resourceTypeName _ = "Blocking"
  createResourceObject Resource.Init{arguments = (destroyStarted, finishDestroy)} =
    pure (Right BlockingObject{destroyStarted, finishDestroy})
  destroyResourceObject object =
    MVar.putMVar object.destroyStarted () >> MVar.takeMVar object.finishDestroy $> Right ()
  describeResourceObject _ _ = pure "blocking"
  probeResourceObject _ = pure (Right "healthy")

instance Concurrent :> es => Resource.ResourceObject (Eff es) BlockingCreateObject where
  type CreationArgs BlockingCreateObject = (MVar.MVar (), MVar.MVar ())
  resourceTypeName _ = "BlockingCreate"
  createResourceObject Resource.Init{arguments = (started, finish)} =
    MVar.putMVar started () >> MVar.takeMVar finish $> Right BlockingCreateObject
  destroyResourceObject _ = pure (Right ())
  describeResourceObject _ _ = pure "blocking create"
  probeResourceObject _ = pure (Right "healthy")

instance Applicative m => Resource.ResourceObject m PersistentObject where
  type CreationArgs PersistentObject = PersistentInit
  resourceTypeName _ = "PersistentTest"
  resourceTTLSeconds = Right . (.persistentTTLSeconds)
  resourcePersistence _ = Resource.PersistentResource
    { encodeResource = \(PersistentObject value) -> value
    , restoreResource = pure . Right . PersistentObject
    }
  createResourceObject Resource.Init{arguments} = pure (Right (PersistentObject arguments.label))
  destroyResourceObject _ = pure (Right ())
  describeResourceObject (PersistentObject value) _ = pure value
  probeResourceObject _ = pure (Right "healthy")

main :: IO ()
main = defaultMain $ testGroup "resource"
  [ testCase "typed heterogeneous resources and local ids" testTypedResources
  , testCase "owner isolation and superuser removal" testOwnership
  , testCase "scoped use clears after exceptions" testScopedException
  , testCase "removal cancels and awaits active users" testRemovalCancelsUsers
  , testCase "cleanup failure restores resource for retry" testCleanupRetry
  , testCase "acquisition is blocked while destruction runs" testBlockedDuringDestroy
  , testCase "manager exit destroys resources" testShutdown
  , testCase "associated resources are destroyed together" testAssociatedCleanup
  , testCase "persistent resources survive manager restart" testPersistentRestart
  , testCase "finite resource life refreshes and can become permanent" testResourceLifetime
  , testCase "finite resources expire automatically" testResourceExpiry
  , testCase "finite resources do not expire during active use" testResourceActiveExpiry
  , testCase "persistent resource expiry includes downtime" testPersistentExpiry
  , testCase "resource names are globally unique and renameable" testResourceNames
  , testCase "resource names are reserved during concurrent creation" testConcurrentResourceNames
  , testCase "rename reserves both names until persistence completes" testRenameReservation
  , testGroup "resource storage rolls back partial writes"
      [testCase operation (testResourceStorageAtomicity operation) | operation <- ["save", "delete", "rename", "lifetime"]]
  , testCase "cancelled creation releases its reserved name" testCancelledCreation
  , testCase "nested leases retain the outer user's cancellation handle" testNestedLeases
  , testCase "untracked leases block destruction and rename until released" testUntrackedLease
  , testCase "cancelled cleanup restores resource availability" testCancelledCleanup
  , testCase "cancelled destruction while awaiting a user preserves the lease" testCancelledAwaitUser
  , testCase "failed persistence destroys the new object exactly once" testPersistenceCleanupOnce
  , testCase "cancellation during lease persistence releases the lease" testCancelledLeasePersistence
  , testCase "Podman sandbox arguments preserve isolation" testPodmanArguments
  , testCase "Podman sandbox command preserves scripts as argv" testPodmanExecArguments
  , testCase "Podman sandbox parses state and truncates retained output" testPodmanOutput
  , testCase "Podman sandbox renders failures and forced cleanup" testPodmanFailures
  , testCase "workspace create, query, update, and destroy" testWorkspaceLifecycle
  , testCase "resource command ids preserve first occurrence" $
      resourceIds "res-2 res-1 res-2 res-3" @?= ["res-2", "res-1", "res-3"]
  , testCase "resource TTL has a five-minute minimum" $ do
      Resource.ttlFromMinutes 4 @?= Left "TTL must be at least 5 minutes."
      Resource.ttlFromMinutes 5 @?= Right (Just 300)
  , testCase "sandboxes are chat scoped" $
      Resource.resourceScope @(Eff '[Concurrent, TypedProcess.TypedProcess, IOE]) (Proxy @Sandbox.Sandbox) @?= Resource.ChatResource
  , testCase "commands stay out of the generic resource list" $
      Resource.resourceListed @(Eff '[Resource.Resource, Concurrency.Concurrency, Concurrent]) (Proxy @Command.Command) @?= False
  , testCase "large command waits do not overflow into immediate polls" testCommandWaitOverflow
  , testCase "timeout conversion saturates at the Int boundary" testTimeoutConversion
  , testCase "resource removal reports partial results independently" testPartialRemoval
  , testGroup "Python JSON-RPC framing"
      [ testCase "round-trips Unicode and embedded newlines" testPythonFrameRoundTrip
      , testCase "rejects malformed and oversized frames" testPythonFrameFailures
      , testCase "rejects malformed worker messages and RPC ids" testPythonProtocolFailures
      ]
  , dependentTestGroup "Python worker" AllFinish
      [ testCase "runs sequential nested calls in one resource lease" testPythonSequentialCalls
      , testCase "runs the complete model, middleware, worker, tools, and resumed-model cycle" testPythonAgentFullStack
      , testCase "maps terminal responses" testPythonTerminalResponses
      , testCase "maps abnormal exit and timeout" testPythonAbnormalResponses
      , testCase "fails closed on injected worker protocol faults" testPythonWorkerFaultMatrix
      , testCase "rejects a missing worker prerequisite" testPythonMissingPrerequisite
      , testCase "isolates host paths and bounds /work" testPythonSandbox
      , testCase "permits external HTTPS" testPythonHTTPS
      , testCase "owner cancellation finalizes the worker" testPythonOwnerCancellation
      , testCase "callback delay consumes the execution deadline" testPythonCallbackDeadline
      , testCase "rejects an overflowing execution deadline" testPythonDeadlineOverflow
      , testCase "gated cleanup is idempotent" testPythonCleanupRace
      , testCase "each run receives fresh /work" testPythonFreshWork
      ]
  ]

testPythonFrameRoundTrip :: Assertion
testPythonFrameRoundTrip = do
  let request = Aeson.object
        [ "jsonrpc" Aeson..= ("2.0" :: Text)
        , "id" Aeson..= ("host:run" :: Text)
        , "method" Aeson..= ("python.run" :: Text)
        , "params" Aeson..= Aeson.object ["code" Aeson..= ("print('你好')\nprint('line two')" :: Text)]
        ]
      examples =
        [ request
        , Aeson.object ["kind" Aeson..= ("completed" :: Text), "content" Aeson..= ("你好\nline two\n" :: Text)]
        , Aeson.object ["kind" Aeson..= ("failed" :: Text), "message" Aeson..= ("cannot continue" :: Text)]
        , Aeson.toJSON
            [ Aeson.object ["ok" Aeson..= True, "content" Aeson..= ("done" :: Text)]
            , Aeson.object
                [ "ok" Aeson..= False
                , "failure" Aeson..= Aeson.object
                    [ "category" Aeson..= ("permission_denied" :: Text)
                    , "message" Aeson..= ("denied" :: Text)
                    , "detail" Aeson..= ("tool is hidden" :: Text)
                    ]
                ]
            ]
        ]
  for_ examples \example ->
    (PythonProtocol.encodeFrame example >>= PythonProtocol.decodeFrame) @?= Right example

testPythonFrameFailures :: Assertion
testPythonFrameFailures = do
  PythonProtocol.decodeFrame @Aeson.Value "{}" @?= Left PythonProtocol.FrameMissingNewline
  case PythonProtocol.decodeFrame @Aeson.Value "{not json}\n" of
    Left PythonProtocol.FrameInvalidJSON{} -> pure ()
    other -> assertFailure [i|expected malformed JSON failure, got #{other}|]
  let oversized = ByteString.replicate (PythonProtocol.maxRpcBytes + 1) 32 <> "\n"
  PythonProtocol.decodeFrame @Aeson.Value oversized
    @?= Left (PythonProtocol.FrameTooLarge (PythonProtocol.maxRpcBytes + 1))
  case PythonProtocol.encodeFrame (Aeson.String (Text.replicate PythonProtocol.maxRpcBytes "x")) of
    Left PythonProtocol.FrameTooLarge{} -> pure ()
    other -> assertFailure [i|expected oversized encoding failure, got #{other}|]

testPythonProtocolFailures :: Assertion
testPythonProtocolFailures = do
  let parse = PythonProtocol.parseWorkerMessage
  assertBool "malformed worker object is rejected" . isLeft $ parse (Aeson.object [])
  assertBool "nonpositive tools id is rejected" . isLeft $ parse (Aeson.object
    [ "jsonrpc" Aeson..= ("2.0" :: Text)
    , "id" Aeson..= (0 :: Int)
    , "method" Aeson..= ("tools.run" :: Text)
    , "params" Aeson..= Aeson.object ["calls" Aeson..= [Aeson.object
        ["name" Aeson..= ("tool" :: Text), "args" Aeson..= Aeson.object []]]]
    ])
  let oversized = Text.replicate (PythonProtocol.maxCompletedBytes + 1) "x"
  assertBool "oversized completion is rejected" . isLeft $ parse (Aeson.object
    [ "jsonrpc" Aeson..= ("2.0" :: Text)
    , "id" Aeson..= ("host:run" :: Text)
    , "result" Aeson..= Aeson.object
        ["kind" Aeson..= ("completed" :: Text), "content" Aeson..= oversized]
    ])
  PythonProtocol.claimToolsRequest (PythonProtocol.Waiting 1) 1
    @?= Right (PythonProtocol.Waiting 2)
  assertBool "duplicate RPC id is rejected" . isLeft $
    PythonProtocol.claimToolsRequest (PythonProtocol.Waiting 2) 1
  assertBool "RPC outside waiting state is rejected" . isLeft $
    PythonProtocol.claimToolsRequest PythonProtocol.RunSent 1
  PythonProtocol.terminalFailure (ExitFailure 152) "CPU limit"
    @?= AgentFailure.budgetExhaustedFailure
      "Python exceeded an operating-system resource limit: ExitFailure 152: CPU limit"
      "CPU limit"
  PythonProtocol.terminalFailure (ExitFailure 1) "traceback"
    @?= AgentFailure.permanentArgumentFailure
      "Python exited before completing: ExitFailure 1: traceback"
      "traceback"

testPythonSequentialCalls :: Assertion
testPythonSequentialCalls = do
  (outcome, calls) <- runManagedPython do
    arguments <- realPythonArgs 10_000_000
    calls <- MVar.newMVar []
    outcome <- Python.runPython Nothing (Resource.Init ownerMessage arguments)
      (\rpcId nested -> do
        MVar.modifyMVarMasked_ calls (pure . (<> [(rpcId, fmap (.name) nested)]))
        pure (nested $> AgentTypes.toolText [i|rpc #{rpcId}|]))
      (PythonTools.PythonRequest $ Text.unlines
        [ "import cosmobot"
        , "assert cosmobot.run_tool('first', {'value': 1})['content'] == 'rpc 1'"
        , "assert cosmobot.run_tool('second', {})['content'] == 'rpc 2'"
        , "cosmobot.complete('continue with this')"
        ])
    (outcome,) <$> MVar.readMVar calls
  outcome @?= PythonProgram.PythonCompleted "continue with this"
  calls @?= [(1, "first" :| []), (2, "second" :| [])]

testPythonAgentFullStack :: Assertion
testPythonAgentFullStack = runManagedPython do
  arguments <- realPythonArgs 10_000_000
  answers <- IORef.newIORef
    [ LLM.chatAnswer ""
        [ LLM.ToolCall "enable-python" AgentTool.toolEnableName
            "{\"tags\":[\"special\"]}"
        ]
    , LLM.chatAnswer ""
        [ LLM.ToolCall "python-outer" PythonTools.runPythonToolName
            "{\"code\":\"import cosmobot, json\\na = cosmobot.run_tool('python_first', {})\\nb = cosmobot.run_tool('python_second', {})\\ncosmobot.complete(json.loads(a['content'])['value'] + '+' + b['content'])\"}"
        ]
    , LLM.chatAnswer "resumed" []
    ]
  executions <- IORef.newIORef ([] :: [Text])
  let recorded name content = AgentTool.tool name AgentTool.noArguments do
        IORef.modifyIORef' executions (<> [name])
        pure (AgentTypes.toolText content)
      tools =
        [ MetaTools.toolEnableTool
        , PythonTools.runPythonTool
        , recorded "python_first" "{\"value\":\"one\"}"
        , recorded "python_second" "two"
        ]
      context = AgentTypes.Context
        { message = ownerMessage
        , input = inputWithImages "compose" []
        , superuser = False
        , systemContext = ""
        , askCommand = "!ask"
        , toolConfig = AgentTypes.defaultToolConfig
        }
      model _ _ = do
        answer <- lift $ IORef.atomicModifyIORef' answers \case
          next : rest -> (rest, next)
          [] -> error "full-stack Python model received an unexpected request"
        pure answer
  LLMTest.runLLMWith
    (\_ -> pure "unused")
    (\_ _ -> pure "unused")
    (\_ _ _ _ -> pure "unused")
    (\_ _ -> pure "unused")
    model do
      runningTools <- traverse (ToolRegistry.startToolRun context) tools
      let metadata = AgentTypes.ToolCallMetadata
            { agentRunId = "python-system"
            , originRunId = "python-system"
            , resourceOwner = Nothing
            }
          runtime = AgentMiddleware.withToolFailureRecovery AgentCore.Runtime
            { runId = "python-system"
            , toolCallMetadata = metadata
            , context
            , tools
            , exposedTools = tools
            , runningTools
            , dispatchToolCall = \callMetadata turn transcript call ->
                ToolRegistry.runToolCallWithTranscript context callMetadata turn transcript tools runningTools call
            , maxTurns = 4
            , modelInputTranscript = \_ turnState -> pure turnState.transcript
            , aroundProgram = \_ program -> program
            , aroundAgentRun = \_ stream -> stream
            , aroundModelTurn = \_ turnState action -> action turnState
            , aroundToolTurn = \_ _ action -> action
            , aroundControlCall = \_ _ _ action -> action
            , aroundToolCall = \_ _ _ action -> action
            }
          configured = PythonMiddleware.withPythonRunner
            (\runTools message owner request ->
              Python.runPython owner (Resource.Init message arguments) runTools request)
            runtime
      timings <- ToolTiming.newToolTimings
      let timed = ToolTiming.withToolTiming Clock.monotonicNanoseconds timings configured
      _outputs S.:> result <- S.toList (Agent.agentStream timed (startWithUser "compose"))
      executed <- IORef.readIORef executions
      liftIO $ do
        executed @?= ["python_first", "python_second"]
        result.status @?= "answered"
        let outerResult = listToMaybe
              [ content
              | message <- toList result.transcript.messages
              , message.toolCallId == Just "python-outer"
              , Just (LLM.TextContent content) <- [message.content]
              ]
        fmap (fst . Text.breakOn "\n[tool_call.elapsed_time: ") outerResult @?= Just "one+two"
        assertBool "outer py result has one timing annotation" $
          maybe False ((== 1) . Text.count "[tool_call.elapsed_time:") outerResult

testPythonTerminalResponses :: Assertion
testPythonTerminalResponses = do
  runOnePython 10_000_000 "import cosmobot; cosmobot.complete('exact content')"
    >>= (@?= PythonProgram.PythonCompleted "exact content")
  runOnePython 10_000_000 "import cosmobot; cosmobot.fail('exact failure')" >>= \case
    PythonProgram.PythonFailed failure -> do
      failure.category @?= AgentTypes.PermanentArgumentError
      failure.userMessage @?= "exact failure"
      failure.detail @?= "exact failure"
    result -> assertFailure [i|expected controlled failure, got #{show result :: String}|]
  runOnePython 10_000_000 "print('captured stdout', end='')"
    >>= (@?= PythonProgram.PythonCompleted "captured stdout")

testPythonAbnormalResponses :: Assertion
testPythonAbnormalResponses = do
  runOnePython 5_000_000 "raise RuntimeError('boom')"
    >>= assertPythonFailure AgentTypes.PermanentArgumentError
  runOnePython 50_000 "while True: pass"
    >>= assertPythonFailure AgentTypes.BudgetExhausted

testPythonWorkerFaultMatrix :: Assertion
testPythonWorkerFaultMatrix = do
  let permanentPrograms =
        [ "if True print('syntax error')"
        , "import sys; sys.exit(0)"
        , "import cosmobot; cosmobot.complete(1)"
        , "import cosmobot; cosmobot.fail('')"
        , [i|import cosmobot; cosmobot.complete('x' * #{PythonProtocol.maxCompletedBytes + 1})|]
        ]
  for_ permanentPrograms \program ->
    runOnePython 10_000_000 program >>= assertPythonFailure AgentTypes.PermanentArgumentError

testPythonMissingPrerequisite :: Assertion
testPythonMissingPrerequisite = runManagedPython do
  Python.preparePythonArgs "/definitely/missing/cosmobot_worker.py" AgentTypes.defaultPythonConfig >>= \case
    Left message -> liftIO $ assertBool "missing worker path was not reported" $
      "missing Python sandbox prerequisite" `Text.isInfixOf` message
    Right _ -> liftIO $ assertFailure "missing Python worker unexpectedly passed health checks"

testPythonSandbox :: Assertion
testPythonSandbox = do
  workspace <- runEff $ FileSystem.runFileSystem (FileSystem.makeAbsolute ".")
  let workspaceLiteral = TextEncoding.decodeUtf8 . LazyByteString.toStrict $ Aeson.encode workspace
  result <- runOnePython 20_000_000 $ Text.unlines
    [ "import errno, os, tempfile"
    , "assert os.getcwd() == '/work'"
    , "assert os.environ['HOME'] == '/work'"
    , "assert os.environ['TMPDIR'] == '/work/tmp'"
    , "assert not os.path.exists('/home')"
    , "assert not os.path.exists('/tmp')"
    , "assert not os.path.exists('/proc')"
    , [i|assert not os.path.lexists(#{workspaceLiteral})|]
    , "assert set(os.listdir('/work')) == {'tmp'}"
    , "assert set(os.listdir('/')) == {'dev', 'etc', 'lib', 'lib64', 'opt', 'usr', 'work'}"
    , "assert not any(key.endswith(('_TOKEN', '_SECRET', '_PASSWORD', '_KEY')) for key in os.environ)"
    , "import socket; assert socket.has_ipv6"
    , "usr_readonly = False"
    , "try: open('/usr/cosmobot-write-probe', 'w').close()"
    , "except OSError as exc: usr_readonly = exc.errno in (errno.EROFS, errno.EACCES)"
    , "assert usr_readonly"
    , "stats = os.statvfs('/work')"
    , "assert stats.f_blocks * stats.f_frsize == 64 * 1024 * 1024"
    , "with tempfile.NamedTemporaryFile() as f: f.write(b'ok'); f.flush()"
    , "full = False"
    , "try:"
    , "    with open('/work/fill', 'wb', buffering=0) as f:"
    , "        for _ in range(65): f.write(b'x' * 1048576)"
    , "except OSError as exc:"
    , "    full = exc.errno == errno.ENOSPC"
    , "assert full"
    , "fork_blocked = False"
    , "try:"
    , "    child = os.fork()"
    , "except OSError as exc:"
    , "    fork_blocked = exc.errno == errno.EAGAIN"
    , "else:"
    , "    if child == 0: os._exit(0)"
    , "    os.waitpid(child, 0)"
    , "assert fork_blocked"
    , "import threading"
    , "thread_blocked = False"
    , "try: threading.Thread(target=lambda: None).start()"
    , "except RuntimeError: thread_blocked = True"
    , "assert thread_blocked"
    , "import cosmobot; cosmobot.complete('isolated')"
    ]
  result @?= PythonProgram.PythonCompleted "isolated"

testPythonHTTPS :: Assertion
testPythonHTTPS = do
  result <- runOnePython 20_000_000 $ Text.unlines
    [ "import urllib.request"
    , "with urllib.request.urlopen('https://example.com', timeout=10) as response: assert response.status == 200"
    , "import cosmobot; cosmobot.complete('https ok')"
    ]
  result @?= PythonProgram.PythonCompleted "https ok"

testPythonOwnerCancellation :: Assertion
testPythonOwnerCancellation = do
  runManagedPython do
    port <- reserveLoopbackPort
    arguments <- realPythonArgs 5_000_000
    started <- MVar.newEmptyMVar
    owner <- Concurrency.forkWithHandle "cancel Python owner" \workerHandle ->
      void $ Python.runPython (Just workerHandle) (Resource.Init ownerMessage arguments)
        (\_ calls -> MVar.putMVar started () $> (calls $> AgentTypes.toolText "continue"))
        (PythonTools.PythonRequest $ Text.unlines
          [ "import cosmobot, socket"
          , "listener = socket.socket()"
          , [i|listener.bind(('127.0.0.1', #{port}))|]
          , "listener.listen()"
          , "cosmobot.run_tool('started', {})"
          , "while True: pass"
          ])
    MVar.takeMVar started
    canConnect port >>= liftIO . (@?= True)
    void (Concurrency.cancel owner.handleId)
    Concurrency.await owner
    awaitUnreachable port 100

reserveLoopbackPort :: IOE :> es => Eff es Socket.PortNumber
reserveLoopbackPort = withTestSocket \socket -> do
    liftIO $ Socket.bind socket (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
    liftIO (Socket.getSocketName socket) >>= \case
      Socket.SockAddrInet port _ -> pure port
      address -> error [i|expected IPv4 loopback address, got #{address}|]

canConnect :: IOE :> es => Socket.PortNumber -> Eff es Bool
canConnect port = isRight <$> trySync (connectLoopback port)

awaitUnreachable :: (Concurrent :> es, IOE :> es) => Socket.PortNumber -> Int -> Eff es ()
awaitUnreachable port attempts =
  canConnect port >>= \case
    False -> pure ()
    True
      | attempts <= 1 -> liftIO $ assertFailure "sandbox listener died with its owner"
      | otherwise -> threadDelay 10_000 >> awaitUnreachable port (attempts - 1)

connectLoopback :: IOE :> es => Socket.PortNumber -> Eff es ()
connectLoopback port = withTestSocket \socket ->
  liftIO $ Socket.connect socket (Socket.SockAddrInet port (Socket.tupleToHostAddress (127, 0, 0, 1)))

withTestSocket :: IOE :> es => (Socket.Socket -> Eff es a) -> Eff es a
withTestSocket = bracket
  (liftIO $ Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
  (liftIO . Socket.close)

testPythonCleanupRace :: Assertion
testPythonCleanupRace = do
  (results, unavailable) <- runManagedPython do
    arguments <- realPythonArgs 5_000_000
    access <- expectRight (Resource.accessFromMessage ownerMessage)
    resourceId <- Resource.createAssociated @Python.PythonWorker Nothing (Resource.Init ownerMessage arguments) >>= expectRight
    results <- Async.concurrently
      (Resource.destroy access resourceId)
      (Resource.destroy access resourceId)
    unavailable <- Resource.withResource @Python.PythonWorker access resourceId Nothing (const (pure ()))
    pure (results, unavailable)
  assertBool "one concurrent destroy succeeds" (Right () `elem` [fst results, snd results])
  unavailable @?= Left Resource.ResourceNotFoundOrNotOwned

testPythonCallbackDeadline :: Assertion
testPythonCallbackDeadline = do
  result <- runManagedPython do
    arguments <- realPythonArgs 1_000_000
    Python.runPython Nothing (Resource.Init ownerMessage arguments)
      (\_ calls -> threadDelay 1_100_000 $> (calls $> AgentTypes.toolText "late"))
      (PythonTools.PythonRequest "import cosmobot; cosmobot.run_tool('slow', {})")
  result @?= PythonProgram.PythonFailed (AgentFailure.budgetExhaustedFailure
    "Python execution timed out."
    "The Python worker exceeded its wall-time budget.")

testPythonDeadlineOverflow :: Assertion
testPythonDeadlineOverflow = runManagedPython do
  workerPath <- liftIO (Paths.getDataFileName "python/cosmobot_worker.py")
  result <- Python.preparePythonArgs workerPath
    AgentTypes.defaultPythonConfig{AgentTypes.wallTimeoutSeconds = 3601}
  liftIO $ case result of
    Left message -> message @?= "Python execution timeout must not exceed one hour."
    Right _ -> assertFailure "expected an overflowing timeout to be rejected"

testPythonFreshWork :: Assertion
testPythonFreshWork = do
  (firstRun, secondRun) <- runManagedPython do
    arguments <- realPythonArgs 30_000_000
    let run code = Python.runPython Nothing (Resource.Init ownerMessage arguments)
          emptyRunTools (PythonTools.PythonRequest code)
    firstRun <- run "open('/work/marker', 'w').write('one')"
    secondRun <- run "import os; assert not os.path.exists('/work/marker')"
    pure (firstRun, secondRun)
  firstRun @?= PythonProgram.PythonCompleted "Python completed successfully."
  secondRun @?= PythonProgram.PythonCompleted "Python completed successfully."

runOnePython :: Int -> Text -> IO PythonProgram.PythonExit
runOnePython timeoutMicroseconds code = runManagedPython do
  arguments <- realPythonArgs timeoutMicroseconds
  result <- Python.runPython Nothing (Resource.Init ownerMessage arguments)
    emptyRunTools (PythonTools.PythonRequest code)
  pure result

realPythonArgs
  :: ( Concurrent :> es
     , FileSystem.FileSystem :> es
     , TypedProcess.TypedProcess :> es
     , Timeout :> es
     , IOE :> es
     )
  => Int
  -> Eff es Python.PythonArgs
realPythonArgs timeoutMicroseconds = do
  workerPath <- liftIO (Paths.getDataFileName "python/cosmobot_worker.py")
  let timeoutSeconds = max 1 ((timeoutMicroseconds + 999_999) `quot` 1_000_000)
      config = AgentTypes.defaultPythonConfig
        { AgentTypes.wallTimeoutSeconds = timeoutSeconds
        }
  Python.preparePythonArgs workerPath config >>= \case
    Left err -> error err
    Right arguments -> pure arguments

emptyRunTools
  :: Applicative m
  => Int
  -> NonEmpty PythonProgram.PythonToolCall
  -> m (NonEmpty AgentTypes.ToolResult)
emptyRunTools _ calls = pure (calls $> AgentTypes.toolText "nested")

assertPythonFailure :: AgentTypes.FailureCategory -> PythonProgram.PythonExit -> Assertion
assertPythonFailure category = \case
  PythonProgram.PythonFailed failure -> failure.category @?= category
  result -> assertFailure [i|expected Python failure, got #{show result :: String}|]

testTypedResources :: Assertion
testTypedResources = runManaged do
  (testInit, _) <- newTestInit "alpha" False
  firstResult <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit}
  secondResult <- Resource.create @OtherObject Resource.Init{message = ownerMessage, arguments = ()}
  liftIO $ firstResult @?= Right "res-1"
  liftIO $ secondResult @?= Right "res-2"
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  liftIO $ access.owner.chatId @?= "100"
  listed <- Resource.list access
  liftIO $ map (.owner) listed @?= replicate 2 access.owner
  liftIO $ map (\item -> (item.resourceType, item.sessionId, item.description, item.probeResult)) listed
    @?= [("Test", Nothing, "alpha", Right "healthy"), ("Other", Nothing, "other", Right "healthy")]
  otherAccess <- expectRight (Resource.accessFromMessage (ownerMessage{senderId = Just "other"}))
  Resource.list otherAccess >>= liftIO . ((@?= ["res-2"]) . map (.resourceId))
  liftIO $ assertBool "resource list reports life" ("life: permanent" `Text.isInfixOf` renderResources listed)
  mismatch <- Resource.withResource @OtherObject access "res-1" Nothing (const (pure ()))
  liftIO $ mismatch @?= Left Resource.ResourceTypeMismatch
  Resource.detail access "res-1" >>= liftIO . (@?= Right "alpha\nlife: permanent")

testOwnership :: Assertion
testOwnership = runManaged do
  (testInit, _) <- newTestInit "owned" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  otherAccess <- expectRight (Resource.accessFromMessage (ownerMessage{senderId = Just "other"}))
  Resource.list otherAccess >>= liftIO . (@?= [])
  Resource.detail otherAccess resourceId >>= liftIO . (@?= Left Resource.ResourceNotFoundOrNotOwned)
  Resource.destroy otherAccess resourceId >>= liftIO . (@?= Left Resource.ResourceNotFoundOrNotOwned)
  let adminMessage = ownerMessage
        { platform = PlatformDiscord
        , chatId = Just "999"
        , senderId = Just "admin"
        , digest = emptyMessageDigest{senderIsSuperuser = True}
        }
  adminAccess <- expectRight (Resource.accessFromMessage adminMessage)
  Resource.list adminAccess >>= liftIO . assertBool "superuser lists resources system-wide" . any ((== resourceId) . (.resourceId))
  Resource.detail adminAccess resourceId >>= liftIO . (@?= Right "owned\nlife: permanent")
  Resource.destroy adminAccess resourceId >>= liftIO . (@?= Right ())
  let missing = ownerMessage{senderId = Nothing}
  liftIO $ Resource.accessFromMessage missing @?= Left Resource.MissingResourceIdentity

testResourceNames :: Assertion
testResourceNames = runManaged do
  (testInit, _) <- newTestInit "named" False
  resourceId <- Resource.createNamed @TestObject "agent-choice" Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  liftIO $ resourceId @?= "agent-choice"
  duplicate <- Resource.createNamed @TestObject "agent-choice" Resource.Init
    { message = ownerMessage{senderId = Just "other"}
    , arguments = testInit
    }
  liftIO $ duplicate @?= Left Resource.ResourceNameAlreadyExists
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  Resource.rename access resourceId "renamed" >>= liftIO . (@?= Right "renamed")
  Resource.withResource @TestObject access resourceId Nothing (pure . (.label))
    >>= liftIO . (@?= Left Resource.ResourceNotFoundOrNotOwned)
  Resource.withResource @TestObject access "renamed" Nothing (pure . (.label))
    >>= liftIO . (@?= Right "named")
  Resource.rename access "renamed" "bad name" >>= liftIO . (@?= Left Resource.InvalidResourceName)

testConcurrentResourceNames :: Assertion
testConcurrentResourceNames = runManaged do
  started <- MVar.newEmptyMVar
  finish <- MVar.newEmptyMVar
  created <- MVar.newEmptyMVar
  _ <- Concurrency.fork "create-named-resource" $
    Resource.createNamed @BlockingCreateObject "reserved" Resource.Init
      { message = ownerMessage
      , arguments = (started, finish)
      } >>= MVar.putMVar created
  MVar.takeMVar started
  duplicate <- Resource.createNamed @OtherObject "reserved" Resource.Init
    { message = ownerMessage{senderId = Just "other"}
    , arguments = ()
    }
  liftIO $ duplicate @?= Left Resource.ResourceNameAlreadyExists
  MVar.putMVar finish ()
  MVar.takeMVar created >>= liftIO . (@?= Right "reserved")

testCancelledCreation :: Assertion
testCancelledCreation = runManaged do
  started <- MVar.newEmptyMVar
  finish <- MVar.newEmptyMVar
  worker <- Concurrency.fork "cancelled-create" $
    void $ Resource.createNamed @BlockingCreateObject "reserved" Resource.Init
      { message = ownerMessage, arguments = (started, finish) }
  MVar.takeMVar started
  Concurrency.cancel worker.handleId >>= liftIO . (@?= True)
  Concurrency.await worker
  Resource.createNamed @OtherObject "reserved" Resource.Init
    { message = ownerMessage, arguments = () }
    >>= liftIO . (@?= Right "reserved")

testNestedLeases :: Assertion
testNestedLeases = runManaged do
  (testInit, destroyed) <- newTestInit "nested" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  innerReleased <- MVar.newEmptyMVar
  stopped <- MVar.newEmptyMVar
  worker <- Concurrency.forkWithHandle "nested-user" \user ->
    void $ Resource.withResource @TestObject access resourceId (Just user) \_ ->
      (do
        Resource.withResource @TestObject access resourceId (Just user) (const (pure ()))
          >>= liftIO . (@?= Right ())
        MVar.putMVar innerReleased ()
        never) `finally` MVar.putMVar stopped ()
  MVar.takeMVar innerReleased
  Resource.destroy access resourceId >>= liftIO . (@?= Right ())
  MVar.tryTakeMVar stopped >>= liftIO . (@?= Just ())
  MVar.tryTakeMVar destroyed >>= liftIO . (@?= Just ())
  Concurrency.lookup worker.handleId >>= liftIO . (@?= Just Concurrency.Cancelled) . fmap (.status)

testUntrackedLease :: Assertion
testUntrackedLease = runManaged do
  (testInit, destroyed) <- newTestInit "untracked" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  Resource.withResource @TestObject access resourceId Nothing (\_ -> do
    Resource.destroy access resourceId >>= liftIO . (@?= Left Resource.ResourceUnavailable)
    Resource.rename access resourceId "new-name" >>= liftIO . (@?= Left Resource.ResourceUnavailable)
    MVar.tryTakeMVar destroyed >>= liftIO . (@?= Nothing))
    >>= liftIO . (@?= Right ())
  Resource.rename access resourceId "new-name" >>= liftIO . (@?= Right "new-name")
  Resource.destroy access "new-name" >>= liftIO . (@?= Right ())

testCancelledCleanup :: Assertion
testCancelledCleanup = runManaged do
  started <- MVar.newEmptyMVar
  finish <- MVar.newEmptyMVar
  resourceId <- Resource.create @BlockingObject Resource.Init
    { message = ownerMessage, arguments = (started, finish) } >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  worker <- Concurrency.fork "cancelled-destroy" $ void (Resource.destroy access resourceId)
  MVar.takeMVar started
  Concurrency.cancel worker.handleId >>= liftIO . (@?= True)
  Concurrency.await worker
  -- Let shutdown finish even if the availability assertion fails.
  MVar.putMVar finish ()
  Resource.withResource @BlockingObject access resourceId Nothing (const (pure ()))
    >>= liftIO . (@?= Right ())

testCancelledAwaitUser :: Assertion
testCancelledAwaitUser = for_ [False, True] \releaseBeforeRollback -> runManaged do
  (testInit, _) <- newTestInit "await-user" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  userReady <- MVar.newEmptyMVar
  userFinish <- MVar.newEmptyMVar
  awaiting <- MVar.newEmptyMVar @_ @()
  user <- Concurrency.forkWithHandle "lease" \leaseHandle ->
    void $ Resource.withResource @TestObject access resourceId (Just leaseHandle) \_ ->
      MVar.putMVar userReady () >> MVar.takeMVar userFinish
  MVar.takeMVar userReady
  worker <- Concurrency.fork "interrupted destroy" $
    interpose @Concurrency.Concurrency (\env op -> case op of
      Concurrency.Cancel target | target == user.handleId -> MVar.putMVar awaiting () >> threadDelay maxBound $> True
      _ -> passthrough env op) $
      void (Resource.destroy access resourceId)
  MVar.takeMVar awaiting
  Resource.withResource @TestObject access resourceId Nothing (const (pure ()))
    >>= liftIO . (@?= Left Resource.ResourceUnavailable)
  let releaseLease = MVar.putMVar userFinish () >> Concurrency.await user
  when releaseBeforeRollback releaseLease
  void (Concurrency.cancel worker.handleId)
  Resource.withResource @TestObject access resourceId Nothing (const (pure ()))
    >>= liftIO . (@?= Right ())
  renamed <- if releaseBeforeRollback
    then do
      Resource.rename access resourceId "released" >>= liftIO . (@?= Right "released")
      pure "released"
    else do
      Resource.rename access resourceId "still-in-use" >>= liftIO . (@?= Left Resource.ResourceUnavailable)
      releaseLease
      pure resourceId
  Resource.destroy access renamed >>= liftIO . (@?= Right ())

testPersistenceCleanupOnce :: Assertion
testPersistenceCleanupOnce = runEff $ runConcurrent $ runPrim $ startKatipE "resource-spec" "test" $
  bracket
    (liftIO (SeldaSQLite.sqliteOpen ":memory:"))
    (\connection -> void (trySync (liftIO (SeldaBackend.seldaClose connection)))) \connection ->
      StorageSQLite.runStorageSQLite connection $ ConcurrencyManager.runConcurrencyManager $
        ResourceManager.runResourceManager do
          count <- IORef.newIORef 0
          liftIO (SeldaBackend.seldaClose connection)
          created <- Resource.createNamed @CountedPersistentObject "failed" Resource.Init
            { message = ownerMessage, arguments = count }
          liftIO $ case created of
            Left Resource.ResourceCreationFailed{} -> pure ()
            other -> assertFailure (show other)
          IORef.readIORef count >>= liftIO . (@?= 1)
          -- Failure must also release the name and avoid registering a phantom.
          Resource.createNamed @OtherObject "failed" Resource.Init
            { message = ownerMessage, arguments = () }
            >>= liftIO . (@?= Right "failed")

testCancelledLeasePersistence :: Assertion
testCancelledLeasePersistence = for_ [False, True] \tracked ->
  runEff $ runConcurrent $ runPrim $ startKatipE "resource-spec" "test" $
    StorageSQLite.runStorageSQLitePath ":memory:" $ ConcurrencyManager.runConcurrencyManager do
      armed <- IORef.newIORef False
      persisting <- MVar.newEmptyMVar
      proceed <- MVar.newEmptyMVar
      called <- MVar.newEmptyMVar
      -- Interpose below the manager so the fault hits its persistence work,
      -- after acquisition and before the user's callback.
      interpose @Storage.Storage (\env op -> do
        block <- IORef.atomicModifyIORef' armed (\enabled -> (False, enabled))
        when block (MVar.putMVar persisting () >> MVar.takeMVar proceed)
        passthrough env op) $ ResourceManager.runResourceManager do
          resourceId <- Resource.createNamed @PersistentObject "leased" Resource.Init
            { message = ownerMessage
            , arguments = PersistentInit{label = "leased", persistentTTLSeconds = Just 600}
            } >>= expectRight
          access <- expectRight (Resource.accessFromMessage ownerMessage)
          IORef.writeIORef armed True
          worker <- Concurrency.forkWithHandle "acquire" \self ->
            void $ Resource.withResource @PersistentObject access resourceId (if tracked then Just self else Nothing)
              (const (MVar.putMVar called ()))
          MVar.takeMVar persisting
          Concurrency.cancel worker.handleId >>= liftIO . (@?= True)
          Concurrency.await worker
          MVar.tryTakeMVar called >>= liftIO . (@?= Nothing)
          -- Rename requires zero active leases, including tracked ones whose
          -- worker has already retired. A later use must still work normally.
          Resource.rename access resourceId "released" >>= liftIO . (@?= Right "released")
          Resource.withResource @PersistentObject access "released" Nothing (const (liftIO Exception.getMaskingState))
            >>= liftIO . (@?= Right Exception.Unmasked)
          Resource.destroy access "released" >>= liftIO . (@?= Right ())

testRenameReservation :: Assertion
testRenameReservation = for_ ["success", "failure", "cancel" :: Text] \mode ->
  runEff $ runConcurrent $ runPrim $ startKatipE "resource-spec" "test" $
    StorageSQLite.runStorageSQLitePath ":memory:" $ ConcurrencyManager.runConcurrencyManager do
      armed <- IORef.newIORef False
      persisting <- MVar.newEmptyMVar
      proceed <- MVar.newEmptyMVar
      interpose @Storage.Storage (\env op -> do
        block <- IORef.atomicModifyIORef' armed (\enabled -> (False, enabled))
        when block do
          MVar.putMVar persisting ()
          MVar.takeMVar proceed
          when (mode == "failure") (throwIO TestFailure)
        passthrough env op) $ ResourceManager.runResourceManager do
          let create name = Resource.createNamed @PersistentObject name Resource.Init
                { message = ownerMessage
                , arguments = PersistentInit{label = name, persistentTTLSeconds = Nothing}
                }
          _ <- create "old" >>= expectRight
          access <- expectRight (Resource.accessFromMessage ownerMessage)
          IORef.writeIORef armed True
          Async.withAsync (Resource.rename access "old" "new") \renaming -> do
            MVar.takeMVar persisting
            -- Capture before resuming, but assert after joining so a failed
            -- assertion cannot strand the rename at its persistence gate.
            oldCollision <- create "old"
            newCollision <- create "new"
            if mode == "cancel" then Async.cancel renaming else MVar.putMVar proceed ()
            renamed <- Async.waitCatch renaming
            liftIO do
              oldCollision @?= Left Resource.ResourceNameAlreadyExists
              newCollision @?= Left Resource.ResourceNameAlreadyExists
              case (mode, renamed) of
                ("failure", Right (Left Resource.ResourceRenameFailed{})) -> pure ()
                ("cancel", Left err) -> assertBool "cancellation propagates" (isJust (fromException err :: Maybe Async.AsyncCancelled))
                ("success", Right (Right "new")) -> pure ()
                _ -> assertFailure (show renamed)
          let (retained, freed) = if mode == "success" then ("new", "old") else ("old", "new")
          Resource.withResource @PersistentObject access retained Nothing (\(PersistentObject label) -> pure label)
            >>= liftIO . (@?= Right "old")
          ResourceStorage.loadResources >>= liftIO . (@?= [retained]) . map (.resourceId)
          create freed >>= liftIO . (@?= Right freed)

testResourceStorageAtomicity :: String -> Assertion
testResourceStorageAtomicity operation =
  runEff $ runConcurrent $ StorageSQLite.runStorageSQLitePath ":memory:" do
    owner <- expectRight (Resource.ownerFromMessage ownerMessage)
    now <- liftIO getCurrentTime
    let stored = ResourceStorage.StoredResource
          { resourceId = "original", resourceType = "PersistentTest", owner
          , sessionId = Just "session", creatorRunId = Just "run", payload = "original payload"
          }
    ResourceStorage.saveResource stored
    ResourceStorage.setResourceLifetime "original" (Just (600, now))
    let (trigger, action) = case operation of
          "save" -> ("BEFORE INSERT ON resources", ResourceStorage.saveResource stored{ResourceStorage.payload = "replacement"})
          "delete" -> ("BEFORE DELETE ON resources", ResourceStorage.deleteResource "original")
          "rename" -> ("BEFORE UPDATE ON resource_creators", ResourceStorage.renameResource "original" "renamed")
          _ -> ("BEFORE INSERT ON resource_lifetimes", ResourceStorage.setResourceLifetime "original" (Just (900, now)))
    Storage.runSelda $ SeldaBackend.withBackend \backend -> liftIO $ void $
      SeldaBackend.runStmt backend
        ("CREATE TRIGGER fail_write " <> trigger <> " BEGIN SELECT RAISE(ABORT, 'injected failure'); END") []
    outcome <- trySync action
    liftIO $ assertBool ("expected injected " <> operation <> " failure") (isLeft outcome)
    ResourceStorage.loadResources >>= liftIO . (@?= [stored])
    ResourceStorage.loadResourceLifetimes >>= liftIO . (@?= [("original", (600, now))])

testScopedException :: Assertion
testScopedException = runManaged do
  (testInit, _) <- newTestInit "scope" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  _ <- trySync $ Resource.withResource @TestObject access resourceId Nothing \_ -> throwIO TestFailure
  Resource.withResource @TestObject access resourceId Nothing (pure . (.label)) >>= liftIO . (@?= Right "scope")

testRemovalCancelsUsers :: Assertion
testRemovalCancelsUsers = runManaged do
  (testInit, destroyed) <- newTestInit "active" False
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  started <- MVar.newEmptyMVar
  stopped <- MVar.newEmptyMVar
  _ <- Concurrency.forkWithHandle "resource-user" \userHandle ->
    void $ Resource.withResource @TestObject access resourceId (Just userHandle) \_ ->
      (MVar.putMVar started () >> never) `finally` MVar.putMVar stopped ()
  MVar.takeMVar started
  Resource.destroy access resourceId >>= liftIO . (@?= Right ())
  MVar.takeMVar stopped
  void (MVar.takeMVar destroyed)

testCleanupRetry :: Assertion
testCleanupRetry = runManaged do
  (testInit, _) <- newTestInit "retry" True
  resourceId <- Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  Resource.destroy access resourceId >>= liftIO . (@?= Left (Resource.ResourceCleanupFailed "cleanup failed"))
  Resource.withResource @TestObject access resourceId Nothing (pure . (.label)) >>= liftIO . (@?= Right "retry")
  Resource.destroy access resourceId >>= liftIO . (@?= Right ())

testBlockedDuringDestroy :: Assertion
testBlockedDuringDestroy = runManaged do
  destroyStarted <- MVar.newEmptyMVar
  finishDestroy <- MVar.newEmptyMVar
  destroyed <- MVar.newEmptyMVar
  resourceId <- Resource.create @BlockingObject Resource.Init
    { message = ownerMessage
    , arguments = (destroyStarted, finishDestroy)
    } >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  _ <- Concurrency.fork "destroy-resource" $
    Resource.destroy access resourceId >>= MVar.putMVar destroyed
  MVar.takeMVar destroyStarted
  Resource.withResource @BlockingObject access resourceId Nothing (const (pure ()))
    >>= liftIO . (@?= Left Resource.ResourceUnavailable)
  MVar.putMVar finishDestroy ()
  MVar.takeMVar destroyed >>= liftIO . (@?= Right ())

testShutdown :: Assertion
testShutdown = do
  destroyed <- runManaged do
    (testInit, destroyed) <- newTestInit "shutdown" False
    void $ Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = testInit}
    pure destroyed
  runEff $ runConcurrent $ void (MVar.takeMVar destroyed)

testAssociatedCleanup :: Assertion
testAssociatedCleanup = runManaged do
  parent <- Concurrency.fork "parent" (pure ())
  (testInit, destroyed) <- newTestInit "child" False
  resourceId <- Resource.createAssociated @TestObject (Just parent) Resource.Init{message = ownerMessage, arguments = testInit} >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  Resource.listAssociated access parent >>= liftIO . (@?= [Resource.AssociatedResource resourceId "Test"])
  Resource.destroyAssociated parent >>= liftIO . (@?= [Right ()])
  Resource.listAssociated access parent >>= liftIO . (@?= [])
  liftIO $ runEff $ runConcurrent $ void (MVar.takeMVar destroyed)

testPersistentRestart :: Assertion
testPersistentRestart =
  runEff $ runConcurrent $ FileSystem.runFileSystem do
    tmp <- FileSystem.getTemporaryDirectory
    unique <- liftIO Unique.newUnique
    let database = tmp </> ("cosmobot-resource-" <> show (Unique.hashUnique unique) <> ".sqlite")
        cleanup = FileSystem.removeFile database
    (do
      persistentId <- liftIO $ runPersistent database do
        persistentId <- Resource.createNamedForRun @PersistentObject "run-1" Nothing "durable-name" Resource.Init
          { message = ownerMessage
          , arguments = PersistentInit{label = "durable", persistentTTLSeconds = Nothing}
          } >>= expectRight
        void $ Resource.create @OtherObject Resource.Init{message = ownerMessage, arguments = ()} >>= expectRight
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.rename access persistentId "renamed-durable" >>= expectRight
      liftIO $ persistentId @?= "renamed-durable"
      listed <- liftIO $ runPersistent database do
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.list access
      liftIO $ map (\resource -> (resource.resourceId, resource.resourceType, resource.description)) listed
        @?= [("renamed-durable", "PersistentTest", "durable")]
      createdByRun <- liftIO $ runPersistent database do
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.listCreatedByRuns access ["run-1"]
      liftIO $ map (.resourceId) createdByRun @?= ["renamed-durable"]
      liftIO $ runPersistent database do
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.destroy access persistentId >>= liftIO . (@?= Right ())
      listedAfter <- liftIO $ runPersistent database do
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.list access
      liftIO $ listedAfter @?= []
      ) `finally` cleanup

testResourceLifetime :: Assertion
testResourceLifetime = runManaged do
  (testInit, _) <- newTestInit "ttl" False
  resourceId <- Resource.create @TestObject Resource.Init
    { message = ownerMessage
    , arguments = testInit{ttlSeconds = Just 1}
    } >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  otherAccess <- expectRight (Resource.accessFromMessage ownerMessage{senderId = Just "other"})
  Resource.keepAlive otherAccess resourceId >>= liftIO . (@?= Left Resource.ResourceNotFoundOrNotOwned)
  threadDelay 600_000
  Resource.withResource @TestObject access resourceId Nothing (const (pure ())) >>= liftIO . (@?= Right ())
  threadDelay 600_000
  Resource.keepAlive access resourceId >>= liftIO . (@?= Right ())
  Resource.detail access resourceId >>= liftIO . \case
    Right detail -> assertBool "detail reports finite life" ("\nlife: 1m" `Text.isSuffixOf` detail)
    Left err -> assertFailure (show err)
  adminAccess <- expectRight (Resource.accessFromMessage ownerMessage
    { senderId = Just "admin"
    , digest = emptyMessageDigest{senderIsSuperuser = True}
    })
  Resource.makePermanent adminAccess resourceId >>= liftIO . (@?= Right ())
  threadDelay 1_200_000
  Resource.list access >>= liftIO . \resources ->
    map (\resource -> (resource.resourceId, resource.remainingLifeMinutes)) resources @?= [(resourceId, Nothing)]

testResourceExpiry :: Assertion
testResourceExpiry = runManaged do
  (testInit, destroyed) <- newTestInit "expiring" False
  resourceId <- Resource.create @TestObject Resource.Init
    { message = ownerMessage
    , arguments = testInit{ttlSeconds = Just 1}
    } >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  threadDelay 1_200_000
  Resource.list access >>= liftIO . (@?= [])
  MVar.tryTakeMVar destroyed >>= liftIO . (@?= Just ())
  Resource.detail access resourceId >>= liftIO . (@?= Left Resource.ResourceNotFoundOrNotOwned)

testResourceActiveExpiry :: Assertion
testResourceActiveExpiry = runManaged do
  (testInit, destroyed) <- newTestInit "active-ttl" False
  resourceId <- Resource.create @TestObject Resource.Init
    { message = ownerMessage
    , arguments = testInit{ttlSeconds = Just 1}
    } >>= expectRight
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  started <- MVar.newEmptyMVar
  finish <- MVar.newEmptyMVar
  worker <- Concurrency.fork "active-ttl-user" $
    void $ Resource.withResource @TestObject access resourceId Nothing \_ ->
      MVar.putMVar started () >> MVar.takeMVar finish
  MVar.takeMVar started
  threadDelay 1_200_000
  Resource.list access >>= liftIO . assertBool "active expired resource remains registered" . any ((== resourceId) . (.resourceId))
  MVar.putMVar finish ()
  Concurrency.await worker
  threadDelay 200_000
  Resource.list access >>= liftIO . (@?= [])
  MVar.tryTakeMVar destroyed >>= liftIO . (@?= Just ())

testPersistentExpiry :: Assertion
testPersistentExpiry =
  runEff $ runConcurrent $ FileSystem.runFileSystem do
    tmp <- FileSystem.getTemporaryDirectory
    unique <- liftIO Unique.newUnique
    let database = tmp </> ("cosmobot-resource-expiry-" <> show (Unique.hashUnique unique) <> ".sqlite")
        cleanup = FileSystem.removeFile database
    (do
      liftIO $ runPersistent database do
        void $ Resource.createNamed @PersistentObject "expires" Resource.Init
          { message = ownerMessage
          , arguments = PersistentInit{label = "expires", persistentTTLSeconds = Just 1}
          } >>= expectRight
      threadDelay 1_100_000
      listed <- liftIO $ runPersistent database do
        threadDelay 200_000
        access <- expectRight (Resource.accessFromMessage ownerMessage)
        Resource.list access
      liftIO $ listed @?= []
      ) `finally` cleanup

testPartialRemoval :: Assertion
testPartialRemoval = runManaged do
  (okInit, _) <- newTestInit "ok" False
  (badInit, _) <- newTestInit "bad" True
  void $ Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = okInit}
  void $ Resource.create @TestObject Resource.Init{message = ownerMessage, arguments = badInit}
  access <- expectRight (Resource.accessFromMessage ownerMessage)
  results <- removeResources access (resourceIds "res-1 missing res-2 res-1")
  liftIO $ results @?=
    [ "- `res-1`: removed"
    , "- `missing`: not found/not owned"
    , "- `res-2`: cleanup failure"
    ]

testPodmanArguments :: Assertion
testPodmanArguments =
  Sandbox.podmanRunArgs "registry.example.test/custom:latest" "sandbox-name" @?=
    [ "run", "--detach", "--name", "sandbox-name", "--security-opt=no-new-privileges"
    , "--memory=1g", "--cpus=1", "--pids-limit=256"
    , "--label", "io.cosmobot.resource=sandbox"
    , "--", "registry.example.test/custom:latest", "tini", "--", "sleep", "infinity"
    ]

testPodmanExecArguments :: Assertion
testPodmanExecArguments = do
  let script = "printf '%s' '$HOME; $(touch /tmp/nope)'"
      args = Sandbox.podmanExecArgs "container-id" 30 7 script
  take 4 args @?= ["exec", "container-id", "bash", "-c"]
  drop (length args - 4) args @?= ["--", "30", "7", Text.unpack script]
  assertBool "sandbox command should be synchronous" ("--detach" `notElem` args)
  assertBool "sandbox wrapper should not use temporary files" (maybe False (not . Text.isInfixOf "/tmp" . Text.pack) (args !!? 4))
  Sandbox.podmanCopyFromArgs "container-id" "/work/out.bin" "/tmp/out.bin" @?=
    ["cp", "--", "container-id:/work/out.bin", "/tmp/out.bin"]
  Sandbox.podmanCopyToArgs "container-id" "/tmp/in.bin" "/work/in.bin" @?=
    ["cp", "--", "/tmp/in.bin", "container-id:/work/in.bin"]

testPodmanOutput :: Assertion
testPodmanOutput = do
  Sandbox.parseInspectRunning "true\n" @?= Right True
  Sandbox.parseInspectRunning "false\n" @?= Right False
  Sandbox.parseInspectRunning "not-json" @?= Left "Podman inspect returned malformed output."
  Sandbox.retainOutput 4 "abcdef" @?= ("abcd", True)
  Sandbox.retainOutput 6 "abcdef" @?= ("abcdef", False)
  Sandbox.retainOutput 1 "é" @?= ("", True)
  Sandbox.retainOutput 2 "é" @?= ("é", False)

testPodmanFailures :: Assertion
testPodmanFailures = do
  Sandbox.podmanCleanupArgs "container-id" @?= ["rm", "--force", "--time", "0", "--ignore", "container-id"]
  Sandbox.renderPodmanFailure "inspect" 125 "" "missing container\n" @?=
    "Podman inspect failed (exit 125): missing container"
  Sandbox.renderPodmanFailure "wait" 1 "" "" @?= "Podman wait failed (exit 1)."

testCommandWaitOverflow :: Assertion
testCommandWaitOverflow = for_ [1, maxBound `div` 32 + 1, maxBound] \seconds -> do
  result <- runManagedPython do
    access <- expectRight (Resource.accessFromMessage ownerMessage)
    awaited <- MVar.newEmptyMVar :: Eff ManagedPythonStack (MVar.MVar ())
    commandId <- Command.createAndStart access Nothing Resource.Init
      { message = ownerMessage, arguments = () }
      (\_ _ -> MVar.takeMVar awaited $> Right "done") >>= expectRight
    interpose @Concurrency.Concurrency (\env op -> case op of
      Concurrency.Await _ -> void (MVar.tryPutMVar awaited ()) >> passthrough env op
      _ -> passthrough env op) $
      Resource.withResource @Command.Command access commandId Nothing (Command.waitCommand seconds)
  result @?= Right (Command.Finished (Right "done") "" "")

testTimeoutConversion :: Assertion
testTimeoutConversion = do
  let limit = toInteger (maxBound :: Int)
      boundary = limit `div` 1_000_000
  for_ [-1, 0, 1, boundary - 1, boundary, boundary + 1, limit, limit + 10] \seconds -> do
    let actual = toInteger (secondsToMicroseconds seconds)
    if seconds <= 0 then actual @?= 0
    else if seconds <= boundary
      then actual `quotRem` seconds @?= (1_000_000, 0)
      else actual @?= limit

testWorkspaceLifecycle :: Assertion
testWorkspaceLifecycle =
  runEff $ runConcurrent $ FileSystem.runFileSystem $ TypedProcess.runTypedProcess do
    tmp <- FileSystem.getTemporaryDirectory
    unique <- liftIO Unique.newUnique
    let root = tmp </> ("cosmobot-workspace-" <> show (Unique.hashUnique unique))
        path = root </> "demo-work"
        cleanup = FileSystem.removePathForcibly root
    (do
      Workspace.createWorkspaceAt root Workspace.WorkspaceArgs{workId = "../escape", goal = "nope", ttlMinutes = 10} >>= \case
        Left err -> liftIO $ err @?= "id may contain only letters, digits, dot, underscore, and hyphen."
        Right _ -> liftIO $ assertFailure "unsafe workspace id was accepted"
      workspace <- Workspace.createWorkspaceAt root Workspace.WorkspaceArgs
        { workId = "demo-work"
        , goal = "initial goal"
        , ttlMinutes = 10
        } >>= expectRight
      Resource.detailResourceObject workspace >>= liftIO . (@?= "WORK.md:\ninitial goal")
      FileSystem.createDirectory (path </> "repo")
      report <- Workspace.queryWorkspace workspace >>= expectRight
      liftIO $ assertBool "query includes WORK.md" ("WORK.md:\ninitial goal" `Text.isInfixOf` report)
      liftIO $ assertBool "query includes depth-one tree" ("repo" `Text.isInfixOf` report)
      Workspace.updateWorkspace workspace "updated goal" >>= liftIO . (@?= Right ())
      updated <- Workspace.queryWorkspace workspace >>= expectRight
      liftIO $ assertBool "query includes updated goal" ("WORK.md:\nupdated goal" `Text.isInfixOf` updated)
      restored <- Workspace.restoreWorkspaceAt root "demo-work" >>= expectRight
      Workspace.queryWorkspace restored >>= liftIO . \case
        Right restoredReport -> assertBool "restored workspace keeps its files" ("WORK.md:\nupdated goal" `Text.isInfixOf` restoredReport)
        Left err -> assertFailure (Text.unpack err)
      let persistence = Resource.resourcePersistence (Proxy @Workspace.Workspace)
            :: Resource.ResourcePersistence
                (Eff '[FileSystem.FileSystem, Concurrent, TypedProcess.TypedProcess, IOE])
                Workspace.Workspace
      liftIO $ case persistence of
        Resource.EphemeralResource -> assertFailure "workspace must be persistent"
        Resource.PersistentResource{encodeResource} -> encodeResource workspace @?= "demo-work"
      Resource.destroyResourceObject workspace >>= liftIO . (@?= Right ())
      FileSystem.doesDirectoryExist path >>= liftIO . (@?= False)
      ) `finally` cleanup

newTestInit :: (Prim :> es, Concurrent :> es) => Text -> Bool -> Eff es (TestInit, MVar.MVar ())
newTestInit label failing = do
  failDestroy <- IORef.newIORef failing
  destroyed <- MVar.newEmptyMVar
  pure (TestInit{label, failDestroy, destroyed, ttlSeconds = Nothing}, destroyed)

ownerMessage :: IncomingMessage
ownerMessage = IncomingMessage
  { eventKind = IncomingMessageCreated
  , replyQuote = Nothing
  , timestamp = Nothing
  , platform = PlatformTelegram
  , kind = ChatPrivate
  , chatId = Just "100"
  , chatAliases = []
  , chatDisplayName = Nothing
  , digest = emptyMessageDigest
  , senderId = Just "owner"
  , senderUsername = Just "owner"
  , senderDisplayName = Nothing
  , senderGlobalDisplayName = Nothing
  , messageId = Just "message"
  , replyToMessageId = Nothing
  , mentions = []
  , mentionUsernames = []
  , imageUrls = []
  , files = []
  , text = ""
  , raw = Aeson.Null
  }

type ManagedStack = '[Resource.Resource, Concurrency.Concurrency, Storage.Storage, KatipE, Prim, Concurrent, IOE]

type ManagedPythonStack =
  '[ Resource.Resource
   , Concurrency.Concurrency
   , Storage.Storage
   , KatipE
   , Process.Process
   , FileSystem.FileSystem
   , Timeout
   , Prim
   , Concurrent
   , Clock.Clock
   , IOE
   ]

runManaged :: Eff ManagedStack a -> IO a
runManaged action =
  runEff $ runConcurrent $ runPrim $ startKatipE "resource-spec" "test" $ StorageSQLite.runStorageSQLitePath ":memory:" $
    ConcurrencyManager.runConcurrencyManager $ ResourceManager.runResourceManager action

runManagedPython :: Eff ManagedPythonStack a -> IO a
runManagedPython action =
  runEff $ Clock.runClock $ runConcurrent $ runPrim $ runTimeout $ FileSystem.runFileSystem $ Process.runProcess $ startKatipE "resource-spec" "test" $
    StorageSQLite.runStorageSQLitePath ":memory:" $
      ConcurrencyManager.runConcurrencyManager $ ResourceManager.runResourceManager action

runPersistent :: FilePath -> Eff ManagedStack a -> IO a
runPersistent database action =
  runEff $ runConcurrent $ runPrim $ startKatipE "resource-spec" "test" $ StorageSQLite.runStorageSQLitePath database $
    ConcurrencyManager.runConcurrencyManager $
      ResourceManager.runResourceManagerWith [ResourceManager.resourceLoader @PersistentObject] action

expectRight :: Applicative m => Either e a -> m a
expectRight = either (const (pure (error "expected Right"))) pure

never :: Concurrent :> es => Eff es ()
never = threadDelay maxBound

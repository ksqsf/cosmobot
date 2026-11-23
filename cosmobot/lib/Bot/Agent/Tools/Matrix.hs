module Bot.Agent.Tools.Matrix
  ( matrixRequestTool
  )
where

import Bot.Agent.Failure (externalServiceFailure)
import Bot.Agent.Tool (parsedArguments, allowWhen, tagged, tool, withDescription)
import Bot.Agent.Tools.Common
import Bot.Agent.Tools.Media (mediaRef)
import qualified Bot.Effect.Media as Media
import Bot.Agent.Types
import Bot.Core.Message (ChatPlatform (PlatformMatrix), IncomingMessage (..))
import qualified Bot.Effect.Matrix as Matrix
import Bot.Prelude
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.List as List
import qualified Data.Text as Text

matrixRequestTool :: (Matrix.Matrix :> es, Media.Media :> es) => BotTool (Eff es)
matrixRequestTool =
  tagged [chatTag]
  . allowWhen matrixSuperuser
  . withDescription "Call an authenticated Matrix Client-Server endpoint. To upload cached file bytes and receive content_uri, POST to _matrix/media/v3/upload with media_id and optional query.filename. Only use Matrix client or media paths; credentials and headers are managed by the bot."
  $ tool "matrix_request"
      (parsedArguments (objectSchema
        [ fieldText "method" "One of: GET, POST, PUT, DELETE."
        , fieldTextArray "path" "Decoded Matrix URL path segments; must start with _matrix/client or _matrix/media."
        , ("query", Aeson.object ["type" Aeson..= ("object" :: Text), "additionalProperties" Aeson..= Aeson.object ["type" Aeson..= ("string" :: Text)]])
        , fieldText "media_id" "Cached file (mf_xxx or media:mf_xxx) to upload instead of a JSON body."
        , ("body", Aeson.object [])
        ] ["method", "path"])
        parseRequest)
      \request -> do
        context <- askToolContext
        if matrixSuperuser context
          then do
            result <- trySync (runRequest request)
            pure $ either (toolFailure . externalServiceFailure "Matrix request failed." . toText . displayException) id result
          else pure (toolFailure (permissionDeniedFailure "matrix_request requires a Matrix superuser." "matrix_request was called outside a Matrix superuser context."))

matrixSuperuser :: Context -> Bool
matrixSuperuser context =
  superuserOnly context && context.message.platform == PlatformMatrix

data Request = JsonRequest Matrix.MatrixClientRequest | Upload Text (Maybe Text)

runRequest :: (Matrix.Matrix :> es, Media.Media :> es) => Request -> Eff es ToolResult
runRequest (JsonRequest request) = toolText . jsonText <$> Matrix.matrixClientCall request
runRequest (Upload ref name) = Media.mediaFileInfoByRef ref >>= \case
  Just info | info.exists -> do
    let filename = fromMaybe info.fileId (name <|> info.sourceName)
    uri <- Matrix.matrixUploadFile info.path filename info.mimeType
    pure (toolText (jsonText (Aeson.object ["content_uri" Aeson..= uri])))
  _ -> pure (toolFailure (permanentArgumentFailure "Cached media unavailable." ref))

parseRequest :: Aeson.Value -> AesonTypes.Parser Request
parseRequest = Aeson.withObject "matrix_request arguments" \object -> do
  methodText <- object Aeson..: Key.fromText "method"
  requestMethod <- case methodText :: Text of
    "GET" -> pure Matrix.MatrixGet
    "POST" -> pure Matrix.MatrixPost
    "PUT" -> pure Matrix.MatrixPut
    "DELETE" -> pure Matrix.MatrixDelete
    _ -> fail "method must be one of: GET, POST, PUT, DELETE."
  requestPath <- object Aeson..: Key.fromText "path"
  unless (isMatrixPath requestPath) $ fail "path must start with _matrix/client or _matrix/media."
  requestQuery <- (object Aeson..:? Key.fromText "query") >>= maybe (pure []) queryPairs
  requestBody <- object Aeson..:? Key.fromText "body"
  mediaId <- object Aeson..:? Key.fromText "media_id"
  case mediaId of
    Just rawId -> do
      unless (requestMethod == Matrix.MatrixPost && requestPath == ["_matrix", "media", "v3", "upload"]) $
        fail "media_id requires POST to _matrix/media/v3/upload."
      when (KeyMap.member "body" object) $ fail "Specify either media_id or body."
      unless (all ((== "filename") . fst) requestQuery) $ fail "Upload query accepts only filename."
      let stripped = Text.strip rawId
      when (Text.null stripped) $ fail "media_id must not be empty."
      pure (Upload (mediaRef stripped) (List.lookup "filename" requestQuery))
    Nothing -> do
      case (requestMethod, requestBody) of
        (Matrix.MatrixPost, Just{}) -> pure ()
        (Matrix.MatrixPut, Just{}) -> pure ()
        (Matrix.MatrixPost, Nothing) -> fail "body is required for POST."
        (Matrix.MatrixPut, Nothing) -> fail "body is required for PUT."
        (_, Nothing) -> pure ()
        _ -> fail "body is only accepted for POST and PUT."
      pure $ JsonRequest Matrix.MatrixClientRequest{method = requestMethod, path = requestPath, query = requestQuery, body = requestBody}

isMatrixPath :: [Text] -> Bool
isMatrixPath = \case
  "_matrix" : "client" : _ : _ -> True
  "_matrix" : "media" : _ : _ -> True
  _ -> False

queryPairs :: AesonTypes.Object -> AesonTypes.Parser [(Text, Text)]
queryPairs = traverse pair . KeyMap.toList
  where
    pair (key, value) = (Key.toText key,) <$> Aeson.parseJSON value

{-|
Module      : Bot.Agent.Tools.Image
Description : Agent image-generation tool
Stability   : experimental
-}

module Bot.Agent.Tools.Image
  ( generateImageTool
  , editImageTool
  , viewImageTool
  )
where

import Bot.Agent.Failure (externalServiceFailure)
import Bot.Agent.Tool (ParsedArguments, parsedArguments, noisy, tool, withDescription)
import Bot.Agent.Tools.Common
import Bot.Agent.Types
import Bot.Core.Message
import qualified Bot.Effect.Chat as Chat
import qualified Bot.Effect.LLM as LLM
import qualified Bot.Effect.Media as Media
import Bot.Prelude
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.Text as Text
import qualified Streaming.Prelude as S

generateImageTool :: (Chat.Chat :> es, LLM.LLM :> es) => BotTool (Eff es)
generateImageTool =
  noisy
  . withDescription "Generate an actual image from a prompt and send it to the current chat. Use this when the user *literally* asks to *draw*, *create*, or *generate* an image, including scheduled future image requests. After using this tool, keep the final answer brief and do not repeat the image URL. Never use this when the user is merely asking for, finding, or searching for an image; instead, use the web search tool."
  $ tool "image_generate"
      (imageArguments False)
      \args -> do
        context <- askToolContext
        let prompt = args.prompt
            options = args.options
        generated <- LLM.askImageWithHistoryWithOptions options [LLM.userWithImages prompt (contextDefaultImageUrls context)]
        case Chat.replyImageUrls generated of
          [] ->
            pure (imageToolError generated)
          imageRef : _ ->
            sendImageToolResult context.message imageRef generated

editImageTool :: (Chat.Chat :> es, LLM.LLM :> es) => BotTool (Eff es)
editImageTool =
  noisy
  . withDescription "Edit one or more existing images with the configured image edit model and send the result to the current chat. Use this when the user asks to modify, restyle, inpaint, combine, or use attached/reference images to create an edited image. Omit image_urls to edit images attached to the current message. Use mask_image_url only when the user supplies an explicit mask image; the mask applies to the first input image."
  $ tool "image_edit"
      (imageArguments True)
      \editArgs -> do
        context <- askToolContext
        let imageRefs = editImageInputRefs context editArgs
        case validateEditImageRefs imageRefs of
          Just failure ->
            pure (toolFailure failure)
          Nothing -> do
            edited <- S.effects (LLM.askImageEditStreamingWithOptions editArgs.options editArgs.prompt imageRefs editArgs.maskImageUrl)
            case Chat.replyImageUrls edited of
              [] ->
                pure (imageToolError edited)
              editedRef : _ ->
                sendImageToolResult context.message editedRef edited

viewImageTool :: Media.Media :> es => BotTool (Eff es)
viewImageTool =
  tool "image_view"
    (requiredText "url" "Image URL to add to the current model context. Use an http://, https://, data:image/*, mxc:// (in Matrix), or existing media: media ID.")
    viewImageUrl

data ImageArgs = ImageArgs
  { prompt :: !Text
  , imageUrls :: ![Text]
  , maskImageUrl :: !(Maybe Text)
  , options :: !LLM.ImageRequestOptions
  }

imageArguments :: Bool -> ParsedArguments ImageArgs
imageArguments editing =
  parsedArguments (objectSchema fields ["prompt"]) $ Aeson.withObject "image arguments" \obj -> do
    prompt <- Text.strip <$> obj Aeson..: "prompt"
    imageUrls <- if editing then cleanImageUrls . fromMaybe [] <$> obj Aeson..:? "image_urls" else pure []
    maskImageUrl <- if editing then textOption obj "mask_image_url" else pure Nothing
    quality <- textOption obj "quality"
    size <- textOption obj "size"
    background <- textOption obj "background"
    moderation <- textOption obj "moderation"
    outputFormat <- fmap Text.toLower <$> textOption obj "output_format"
    frameCount <- if editing then pure Nothing else obj Aeson..:? "frame_count"
    frameDurationMs <- if editing then pure Nothing else obj Aeson..:? "frame_duration_ms"
    let options = LLM.ImageRequestOptions{quality, size, background, moderation, outputFormat, frameCount, frameDurationMs}
        -- Provider defaults are resolved by the transport; validate explicit controls here.
        validationOptions = options{LLM.outputFormat = outputFormat <|> Just "gif"}
    either (fail . Text.unpack) pure (LLM.validateImageRequestOptions (editing && isJust outputFormat) validationOptions)
    pure ImageArgs{prompt, imageUrls, maskImageUrl, options}
  where
    fields =
      [ fieldText "prompt" "Image instruction. Include subject, style, text, and constraints; for edits describe what to preserve. For GIF generation describe motion and the desired loop."
      , fieldText "quality" "Optional provider-supported quality: low, medium, high, xhigh, max, auto, standard, or hd."
      , fieldText "size" "Optional provider-supported size, e.g. 1024x1024 or auto. GIF dimensions describe each frame and must be multiples of 16; auto lets the API fit its pixel budget."
      , fieldText "background" "Optional provider-supported background: transparent, opaque, or auto."
      , fieldText "moderation" "Optional provider-supported moderation: auto or low."
      , fieldText "output_format" (if editing then "Optional output format: png, jpeg, or webp. GIF output is not supported for editing." else "Optional output format: png, jpeg, webp, or gif. Animated GIF output requires a supporting Image API model such as GPT Image 2.6.")
      ] <> if editing then
        [ fieldTextArray "image_urls" "Optional input image URLs or data references (up to 16). Omit to use attached images. Supports base64, https://, or file://."
        , fieldText "mask_image_url" "Optional explicit mask matching the first input image size and format, with an alpha channel."
        ] else
        [ fieldInteger "frame_count" "GIF only: 2–64 frames; API default 9."
        , fieldInteger "frame_duration_ms" "GIF only: 20–2000 milliseconds per frame, rounded by the API to 10 ms; default 200."
        ]

textOption :: Aeson.Object -> Aeson.Key -> AesonTypes.Parser (Maybe Text)
textOption obj key =
  (>>= nonEmptyText) <$> obj Aeson..:? key

cleanImageUrls :: [Text] -> [Text]
cleanImageUrls =
  filter (not . Text.null) . map Text.strip

editImageInputRefs :: Context -> ImageArgs -> [Text]
editImageInputRefs context editArgs =
  if null editArgs.imageUrls
    then contextDefaultImageUrls context
    else editArgs.imageUrls

contextDefaultImageUrls :: Context -> [Text]
contextDefaultImageUrls context =
  messageInputImageUrls context.input

validateEditImageRefs :: [Text] -> Maybe Failure
validateEditImageRefs imageRefs
  | null imageRefs =
      Just (permanentArgumentFailure "image_edit requires at least one input image." "image_edit requires at least one input image. Attach an image to the message or provide image_urls.")
  | length imageRefs > 16 =
      Just (permanentArgumentFailure "image_edit accepts at most 16 input images." "image_edit accepts at most 16 input images.")
  | otherwise =
      Nothing

nonEmptyText :: Text -> Maybe Text
nonEmptyText text =
  let stripped = Text.strip text
  in if Text.null stripped then Nothing else Just stripped

viewImageUrl :: Media.Media :> es => Text -> Eff es ToolResult
viewImageUrl rawUrl
  | not (supportedViewImageUrl url) =
      pure (toolFailure (permanentArgumentFailure "image_view does not support this URL scheme." "image_view accepts only HTTP(S), data:image/*, mxc://, or existing media: references."))
  | otherwise = do
      mediaRef <- Media.normalizeMediaRef url
      if isMediaRef mediaRef
        then cachedImageContext mediaRef
        else pure (toolFailure (permanentArgumentFailure "image_view could not cache an image URL." "image_view could not cache the image URL."))
  where
    url = Text.strip rawUrl

supportedViewImageUrl :: Text -> Bool
supportedViewImageUrl url =
  isMediaRef url || any (`Text.isPrefixOf` Text.toLower url) ["http://", "https://", "data:image/", "mxc://"]

isMediaRef :: Text -> Bool
isMediaRef ref =
  "media:" `Text.isPrefixOf` Text.strip ref

cachedImageContext :: Media.Media :> es => Text -> Eff es ToolResult
cachedImageContext mediaRef =
  Media.mediaFileInfoByRef mediaRef >>= \case
    Just info
      | "image/" `Text.isPrefixOf` Text.toLower info.mimeType ->
          pure (toolTextWithImages (jsonText (Aeson.object
            [ "result" Aeson..= ("ok" :: Text)
            , "media_id" Aeson..= mediaRef
            ])) [mediaRef])
    _ ->
      pure (toolFailure (permanentArgumentFailure "image_view URL is not a cached image." "image_view URL is not a cached image."))

sendImageToolResult :: Chat.Chat :> es => IncomingMessage -> Text -> Text -> Eff es ToolResult
sendImageToolResult message imageRef body = do
  sent <- Chat.replyTo message body
  pure $ case listToMaybe (rights sent) of
    Just messageId ->
      toolTextWithImages
        (jsonText (Aeson.object
          [ "result" Aeson..= ("ok" :: Text)
          , "message_id" Aeson..= messageIdText messageId
          , "media_id" Aeson..= imageRef
          ]))
        [imageRef]
    Nothing ->
      imageToolError (Text.intercalate "; " (lefts sent))

imageToolError :: Text -> ToolResult
imageToolError message =
  toolFailure (externalServiceFailure result errorMessage)
  where
    result = jsonText $ Aeson.object
      [ "result" Aeson..= ("error" :: Text)
      , "error_message" Aeson..= errorMessage
      ]
    errorMessage
      | Text.null (Text.strip message) = "Image operation returned no image."
      | otherwise = Text.strip message

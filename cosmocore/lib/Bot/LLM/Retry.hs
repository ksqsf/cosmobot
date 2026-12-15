{-# LANGUAGE ScopedTypeVariables #-}
{-|
Module      : Bot.LLM.Retry
Description : LLM retry and response validation policy
Stability   : experimental
-}

module Bot.LLM.Retry
  ( retryLLMStreamRequest
  , retryLLMStreamRequestWith
  )
where

import Bot.Prelude
import qualified Bot.LLM.Types as LLM
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.List as List
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types.Header as HTTPHeader
import qualified Network.HTTP.Types.Status as HTTPStatus
import qualified Streaming.Prelude as S
import GHC.Clock (getMonotonicTimeNSec)

maxLLMRetries :: Int
maxLLMRetries =
  3

-- | Longest server-requested Retry-After we wait for. Longer requests (for
-- example quota cooldowns of hours or days) fail immediately instead of
-- holding the agent run open.
maxRetryAfterSeconds :: Int
maxRetryAfterSeconds =
  60

retryLLMStreamRequest
  :: (Concurrent :> es, IOE :> es, KatipE :> es)
  => Text
  -> Stream (Of a) (Eff es) r
  -> Stream (Of a) (Eff es) r
retryLLMStreamRequest =
  retryLLMStreamRequestWith sleepSeconds
  where
    -- Fit each threadDelay argument without overflowing or shortening the wait.
    sleepSeconds seconds
      | seconds <= 0 = pure ()
      | otherwise = do
          let chunk = min seconds (maxBound `div` 1_000_000)
          threadDelay (chunk * 1_000_000)
          sleepSeconds (seconds - chunk)

retryLLMStreamRequestWith
  :: (IOE :> es, KatipE :> es)
  => (Int -> Eff es ())
  -> Text
  -> Stream (Of a) (Eff es) r
  -> Stream (Of a) (Eff es) r
retryLLMStreamRequestWith sleep label source =
  go 0
  where
    go retries =
      do
        startedAt <- lift monotonicMilliseconds
        consume startedAt retries False source

    consume startedAt retries yielded stream = do
      next <- lift (trySync (S.next stream))
      case next of
        Left err
          | not yielded
          , retries < maxLLMRetries
          , retryableHTTPFailure err -> do
              let nextRetry = retries + 1
              case retryDelaySeconds nextRetry err of
                Left requested -> lift do
                  $(logWarning) [i|#{label} failed with #{LLM.llmExceptionSummary err}; not retrying because Retry-After #{requested}s exceeds #{maxRetryAfterSeconds}s|]
                  throwIO err
                Right delaySeconds -> do
                  lift do
                    finishedAt <- monotonicMilliseconds
                    $(logWarning) [i|#{label} failed with #{LLM.llmExceptionSummary err}; retrying attempt #{nextRetry + 1}/#{maxLLMRetries + 1} after #{delaySeconds}s elapsed_ms=#{finishedAt - startedAt}|]
                    sleep delaySeconds
                  go nextRetry
          | otherwise ->
              lift (throwIO err)
        Right (Left result) ->
          pure result
        Right (Right (chunk, rest)) -> do
          S.yield chunk
          consume startedAt retries True rest

monotonicMilliseconds :: IOE :> es => Eff es Integer
monotonicMilliseconds =
  fromIntegral . (`div` 1_000_000) <$> liftIO getMonotonicTimeNSec

retryableHTTPFailure :: SomeException -> Bool
retryableHTTPFailure err =
  case fromException err of
    Just (HTTP.HttpExceptionRequest _ content) ->
      retryableHTTPContent content
    _ ->
      False

retryableHTTPContent :: HTTP.HttpExceptionContent -> Bool
retryableHTTPContent = \case
  HTTP.StatusCodeException response _ ->
    HTTPStatus.statusCode (HTTP.responseStatus response) `elem` [408, 425, 429, 500, 502, 503, 504]
  HTTP.ResponseTimeout ->
    True
  HTTP.ConnectionTimeout ->
    True
  HTTP.ConnectionFailure{} ->
    True
  HTTP.NoResponseDataReceived ->
    True
  HTTP.IncompleteHeaders ->
    True
  HTTP.ConnectionClosed ->
    True
  HTTP.ResponseBodyTooShort{} ->
    True
  _ ->
    False

-- | Delay before the given retry, or the refused Retry-After when the server
-- asks for a longer wait than 'maxRetryAfterSeconds'.
retryDelaySeconds :: Int -> SomeException -> Either Integer Int
retryDelaySeconds retryNumber err =
  case retryAfterSeconds err of
    Just requested
      | requested > toInteger maxRetryAfterSeconds ->
          Left requested
    requested ->
      Right (max (2 ^ retryNumber) (maybe 0 fromInteger requested))

retryAfterSeconds :: SomeException -> Maybe Integer
retryAfterSeconds err =
  case fromException err of
    Just (HTTP.HttpExceptionRequest _ (HTTP.StatusCodeException response _)) ->
      List.lookup HTTPHeader.hRetryAfter (HTTP.responseHeaders response) >>= parseDeltaSeconds
    _ ->
      Nothing

parseDeltaSeconds :: ByteString.ByteString -> Maybe Integer
parseDeltaSeconds raw =
  case ByteString.readInteger raw of
    Just (seconds, rest)
      | seconds >= 0
      , ByteString.all (\char -> char >= '0' && char <= '9') raw
      , ByteString.null rest ->
          Just seconds
    _ ->
      Nothing

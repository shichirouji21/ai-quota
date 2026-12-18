-- | Codex: the read-only rate-limit exchange with @codex app-server@ and
-- the normalization of its answer.
--
-- The client sends exactly three messages, in order: @initialize@ (id 1),
-- the @initialized@ notification and @account/rateLimits/read@ (id 2), then
-- closes stdin. Notifications, responses with other ids and requests from
-- the server are ignored and never answered. Nothing else is ever sent.
module Nokori.Provider.Codex
  ( codexSpec
  , codexLimits
  , clientMessages
  , fetchCodex
  , normalizeCodex
  , classifyRpcError
  , planTypes
  ) where

import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)

import Nokori.Model
import Nokori.Money (parseDecimal)
import Nokori.Provider.Json
import Nokori.Seam.Process
import Nokori.Time (posixSeconds)
import Nokori.Version (versionText)

codexSpec :: [String] -> Spec
codexSpec removeEnv = Spec "codex" ["app-server", "--stdio"] removeEnv

-- | 15 seconds for the whole exchange; lines of at most 1 MiB, 4 MiB in all.
codexLimits :: Limits
codexLimits = Limits 15 1048576 4194304 4096

-- | The three client messages, byte for byte.
clientMessages :: [ByteString]
clientMessages =
  [ "{\"id\":1,\"method\":\"initialize\",\"params\":{\"clientInfo\":{\"name\":\"nokori-meter\",\"version\":\""
      <> TE.encodeUtf8 versionText
      <> "\"}}}\n"
  , "{\"method\":\"initialized\"}\n"
  , "{\"id\":2,\"method\":\"account/rateLimits/read\"}\n"
  ]

-- | Run the exchange and normalize the answer.
fetchCodex :: Processes -> [String] -> IO UTCTime -> IO SourceOutcome
fetchCodex procs removeEnv clock = do
  r <- session procs (codexSpec removeEnv) codexLimits exchange
  case r of
    Left ProgramNotFound -> pure (Failed FailUnavailable ReasonNotInstalled)
    Left SpawnRefused -> pure (Failed FailError ReasonStartFailed)
    Left f -> pure (sessionFailure f)
    Right (Left outcome) -> pure outcome
    Right (Right result) -> do
      now <- clock
      pure $ either (Failed FailError) Answered (normalizeCodex now result)
  where
    exchange s = case clientMessages of
      [initialize, initialized, readLimits] -> do
        sent <- sessionSend s initialize
        case sent of
          Left f -> pure (Left (sessionFailure f))
          Right () -> do
            first <- awaitResponse s 1
            case first of
              Left outcome -> pure (Left outcome)
              Right _ -> do
                _ <- sessionSend s initialized
                sent' <- sessionSend s readLimits
                case sent' of
                  Left f -> pure (Left (sessionFailure f))
                  Right () -> awaitResponse s 2
      _ -> pure (Left (Failed FailError ReasonInternal))

sessionFailure :: Failure -> SourceOutcome
sessionFailure = \case
  TimedOut -> Failed FailError ReasonTimeout
  OutputTooLarge -> Failed FailError ReasonResponseTooLarge
  EndOfOutput -> Failed FailError ReasonProtocolError
  ProgramNotFound -> Failed FailUnavailable ReasonNotInstalled
  SpawnRefused -> Failed FailError ReasonStartFailed

-- | Read lines until the response with this id: its result object, or the
-- outcome of its error. Everything else is skipped.
awaitResponse :: Session -> Integer -> IO (Either SourceOutcome Obj)
awaitResponse s want = loop
  where
    loop = do
      line <- sessionReadLine s
      case line of
        Left f -> pure (Left (sessionFailure f))
        Right bytes
          | BS.all (`elem` [32, 9, 13]) bytes -> loop
          | otherwise -> case parseObject bytes of
              Nothing -> pure (Left (Failed FailError ReasonProtocolError))
              Just msg
                | isNull (field "method" msg)
                , Just i <- field "id" msg >>= integer
                , i == want ->
                    case (object "result" msg, object "error" msg) of
                      (_, Just err) -> pure (Left (classifyRpcError err))
                      (Just result, _) -> pure (Right result)
                      _ -> pure (Left (Failed FailError ReasonProtocolError))
                | otherwise -> loop

-- | An RPC error that speaks of authentication is a login problem; any
-- other is an RPC error. The message is read for this only.
classifyRpcError :: Obj -> SourceOutcome
classifyRpcError err
  | any (`T.isInfixOf` msg) ["not authenticated", "authentication", "unauthorized", "login", "401"] =
      Failed FailAuth ReasonNotLoggedIn
  | otherwise = Failed FailError ReasonRpcError
  where
    msg = T.toLower (maybe "" id (field "message" err >>= text))

-- | Codex plan types, a closed set; anything else is "unrecognized".
planTypes :: [Text]
planTypes =
  [ "free", "go", "plus", "pro", "prolite", "promax", "team", "self_serve_business_prolite"
  , "self_serve_business_usage_based", "business", "ent26", "enterprise_cbp_automation"
  , "enterprise_cbp_usage_based", "enterprise", "edu", "edu_plus", "edu_pro", "sci", "sci_plus", "unknown"
  ]

-- | The rate-limit answer as a snapshot. Windows of up to 24 hours are the
-- five-hour metric, longer ones the weekly metric; without a duration the
-- primary window is the five-hour one and the secondary the weekly one.
-- When a limit is reached and a window is missing, that metric is unknown
-- with the limit-reached reason. Only modeled fields are kept.
normalizeCodex :: UTCTime -> Obj -> Either Reason Snapshot
normalizeCodex now result = case object "rateLimits" result of
  Nothing -> Left ReasonProtocolError
  Just rl ->
    let windows = catMaybes [window "primary" rl, window "secondary" rl]
        (kept, ignored) = dedupe windows
        reached = case field "rateLimitReachedType" rl of
          Just (A.String t) -> Just (reachedFrom t)
          Just A.Null -> Nothing
          Nothing -> Nothing
          Just _ -> Just ReachedUnrecognized
        absent =
          [ (m, Absent (Unknown (UnknownLimitReached t)))
          | Just t <- [reached]
          , m <- [CodexFiveHour, CodexWeekly]
          , m `notElem` map fst kept
          ]
        plan = case field "planType" rl of
          Just (A.String t) -> Just (if t `elem` planTypes then t else "unrecognized")
          _ -> Nothing
        notes = maybe [] (\t -> [NoteLimitReached t]) reached <> maybe [] (\c -> [NoteCredits c]) (credits rl)
    in Right (Snapshot now (kept <> absent) plan notes ignored)
  where
    dedupe ws =
      let go _ acc n [] = (reverse acc, n)
          go seen acc n ((m, st) : rest)
            | m `elem` seen = go seen acc (n + 1) rest
            | otherwise = go (m : seen) ((m, st) : acc) n rest
      in go [] [] 0 ws
    window slot rl = do
      w <- object slot rl
      used <- field "usedPercent" w >>= number
      let minutes = field "windowDurationMins" w >>= integer
          reset = field "resetsAt" w >>= integer >>= posixSeconds
          name = windowName' slot minutes
          metric = case minutes of
            Just m -> if m <= 1440 then CodexFiveHour else CodexWeekly
            Nothing -> if slot == "primary" then CodexFiveHour else CodexWeekly
      pure (metric, Reported (ValueWindow (Window name (mkPercent used) reset minutes)))
    windowName' slot = \case
      Nothing -> if slot == "primary" then "5h" else "weekly"
      Just m
        | m <= 720 -> "5h"
        | m <= 1440 -> "daily"
        | m <= 11520 -> "weekly"
        | otherwise -> "monthly"
    reachedFrom t = case t of
      "rate_limit_reached" -> ReachedRateLimit
      "workspace_owner_credits_depleted" -> ReachedOwnerCreditsDepleted
      "workspace_member_credits_depleted" -> ReachedMemberCreditsDepleted
      "workspace_owner_usage_limit_reached" -> ReachedOwnerUsageLimit
      "workspace_member_usage_limit_reached" -> ReachedMemberUsageLimit
      _ -> ReachedUnrecognized
    credits rl = do
      c <- object "credits" rl
      let unlimited = field "unlimited" c >>= bool
          balance = field "balance" c
      pure $ case (unlimited, balance) of
        (Just True, _) -> CreditsUnlimited
        (_, Just (A.String b)) -> maybe CreditsUnrecognized CreditsBalance (parseDecimal b)
        (_, b) | isNull b -> CreditsNone
        _ -> CreditsUnrecognized

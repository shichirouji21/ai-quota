-- | GitHub Copilot through the user's own @gh@ login:
-- @gh api /copilot_internal/user@, an undocumented endpoint that the
-- editor extensions use.
module Nokori.Provider.Copilot
  ( copilotSpec
  , copilotLimits
  , fetchCopilot
  , normalizeCopilot
  , classifyGhFailure
  , planLabel
  ) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.List (mapAccumL)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)
import System.Exit (ExitCode (..))

import Nokori.Model
import Nokori.Provider.Json
import Nokori.Seam.Process
import Nokori.Time (parseInstant)
import Nokori.Token (isLabel, slugify)

copilotSpec :: [String] -> Spec
copilotSpec = Spec "gh" ["api", "/copilot_internal/user", "-H", "Accept: application/json"]

-- | 10 seconds; at most 1 MiB of answer; the first 4 KiB of stderr.
copilotLimits :: Limits
copilotLimits = Limits 10 1048576 1048576 4096

fetchCopilot :: Processes -> [String] -> IO UTCTime -> IO SourceOutcome
fetchCopilot procs removeEnv clock = do
  r <- capture procs (copilotSpec removeEnv) copilotLimits
  case r of
    Left ProgramNotFound -> pure (Failed FailUnavailable ReasonNotInstalled)
    Left SpawnRefused -> pure (Failed FailError ReasonStartFailed)
    Left TimedOut -> pure (Failed FailError ReasonTimeout)
    Left OutputTooLarge -> pure (Failed FailError ReasonResponseTooLarge)
    Left EndOfOutput -> pure (Failed FailError ReasonProtocolError)
    Right (Captured (ExitFailure n) _ err) -> pure (classifyGhFailure n err)
    Right (Captured ExitSuccess out _) -> case parseObject out of
      Nothing -> pure (Failed FailError ReasonProtocolError)
      Just o -> Answered . (\now -> normalizeCopilot now o) <$> clock

-- | A failed @gh@: its stderr is read to classify the failure, never shown.
classifyGhFailure :: Int -> BC.ByteString -> SourceOutcome
classifyGhFailure code err
  | any (`T.isInfixOf` low) ["gh auth login", "not logged", "authentication"] = Failed FailAuth ReasonNotLoggedIn
  | Just status <- httpStatus = case status of
      401 -> Failed FailAuth ReasonAuthRejected
      403 -> Failed FailAuth ReasonAuthRejected
      429 -> Failed FailUnavailable ReasonRateLimited
      s | s >= 500 && s <= 599 -> Failed FailUnavailable (ReasonServerError s)
      s -> Failed FailError (ReasonHttpStatus s)
  | otherwise = Failed FailError (ReasonExitStatus code)
  where
    low = T.toLower (T.pack (BC.unpack err))
    httpStatus = case T.breakOn "http " low of
      (_, rest) | not (T.null rest) ->
        let digits = T.takeWhile isDigit (T.drop 5 rest)
        in if T.length digits == 3 then Just (read (T.unpack digits)) else Nothing
      _ -> Nothing

-- | A plan label is shown when it is a short token (the label grammar, or
-- a lower-case slug); otherwise "unrecognized".
planLabel :: Text -> Text
planLabel t
  | isLabel t || (not (T.null t) && slugify t == t) = t
  | otherwise = "unrecognized"

-- | The Copilot answer as a snapshot. Snapshots without quota are skipped;
-- unlimited ones are typed unlimited; a missing percentage is computed
-- from entitlement and remaining when both exist, otherwise the quota is
-- unknown. Other snapshots get slugs of their names (made unique in key
-- order). An answer with no snapshot at all whose @access_type_sku@ is
-- exactly @no_access@ says the account has no Copilot: premium requests
-- are then not applicable. Only modeled fields are kept.
normalizeCopilot :: UTCTime -> Obj -> Snapshot
normalizeCopilot now o =
  Snapshot
    { snapFetchedAt = now
    , snapMetrics = metrics
    , snapPlan = planLabel <$> (field "copilot_plan" o >>= text)
    , snapNotes = []
    , snapIgnored = 0
    }
  where
    reset = case field "quota_reset_date_utc" o >>= text >>= parseInstant of
      Just t -> Just t
      Nothing -> field "quota_reset_date" o >>= text >>= parseInstant
    snapshots = maybe [] (map (\(k, v) -> (K.toText k, v)) . KM.toList) (object "quota_snapshots" o)
    withQuota = [(name, snap) | (name, A.Object snap) <- snapshots, (field "has_quota" snap >>= bool) == Just True]
    noAccess = null snapshots && (field "access_type_sku" o >>= text) == Just "no_access"
    metrics
      | noAccess = [(CopilotPremium, Absent (NotApplicable NaNoCopilotAccess))]
      | otherwise = snd (mapAccumL entry [] withQuota)
    entry used (name, snap)
      | name == "premium_interactions" = (used, (CopilotPremium, state "premium_interactions" "premium_requests" snap))
      | otherwise =
          let base = slugify name
              candidates = base : [base <> "_" <> T.pack (show i) | i <- [2 :: Int ..]]
              slug = case filter (`notElem` used) candidates of
                (s : _) -> s
                [] -> base
          in (slug : used, (CopilotOther slug, state slug "ai_credits" snap))
    state name unit snap
      | (field "unlimited" snap >>= bool) == Just True = Reported (ValueQuota (Quota name unit QuotaUnlimited reset))
      | otherwise =
          let entitlement = field "entitlement" snap >>= number
              remaining = field "remaining" snap >>= number
              creditsUsed = field "credits_used" snap >>= number
              given = field "percent_remaining" snap >>= number
              computed = case (entitlement, remaining) of
                (Just e, Just r) | e > 0 -> Just (r * 100 / e)
                _ -> Nothing
              used = case creditsUsed of
                Just u | u /= 0 -> Just u
                _ -> (-) <$> entitlement <*> remaining
          in case maybe computed Just given of
               Nothing -> Absent (Unknown UnknownNotReported)
               Just pct -> Reported (ValueQuota (Quota name unit (QuotaLimited used entitlement remaining (mkPercent pct)) reset))

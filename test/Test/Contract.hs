-- | The output contract document is part of the interface: every example
-- it shows is produced here and compared byte for byte, and every reason
-- code of the program is listed in it.
module Test.Contract
  ( tests
  , examples
  , contractPath
  ) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import qualified Data.ByteString.Char8 as BC
import Nokori.App (ConfigRead (..), World (..))
import qualified Nokori.App as App
import Nokori.Config (defaultConfig)
import Nokori.Model
import Nokori.Money (Money (..), usd)
import Nokori.Render.Common (RenderEnv (..))
import Nokori.Render.Debug (renderDebug)
import Nokori.Render.Human (renderCompact, renderHuman)
import Nokori.Render.Json (renderJson)
import Nokori.Render.Statusline (renderStatusline)
import Nokori.Select (assembleReport)
import Test.Support

contractPath :: FilePath
contractPath = "docs/output-contract.md"

tests :: TestTree
tests =
  testGroup
    "output contract document"
    [ testCase "every documented example is what nokori prints" $ do
        doc <- TIO.readFile contractPath
        let documented = exampleBlocks doc
        outputs <- examples
        map fst documented @?= map fst outputs
        mapM_ (\((name, want), (_, got)) -> assertBool ("example " <> T.unpack name <> ":\n" <> T.unpack got) (want == got)) (zip documented outputs)
    , testCase "every reason code is documented" $ do
        doc <- TIO.readFile contractPath
        let missing = [c | c <- allCodes, not (("`" <> c <> "`") `T.isInfixOf` doc)]
        missing @?= []
    ]

-- | All codes nokori can print: failure reasons, absence reasons, limit
-- states and the other closed sets of the JSON output.
allCodes :: [Text]
allCodes =
  map reasonCode
    [ ReasonNotInstalled, ReasonStartFailed, ReasonNotLoggedIn, ReasonAuthRejected, ReasonCredentialExpired
    , ReasonCredentialUnavailable, ReasonIdentityUnknown
    , ReasonTimeout, ReasonProtocolError, ReasonRpcError, ReasonExitStatus 1, ReasonHttpStatus 404
    , ReasonRateLimited, ReasonServerError 500, ReasonNetworkError, ReasonTlsTrustUnavailable
    , ReasonResponseTooLarge, ReasonAttributionMismatch, ReasonBillingUserIdMissing
    , ReasonBillingKeyNotConfigured, ReasonBillingKeyUnset "K", ReasonBillingKindUndecidable, ReasonSpendLimitsNotSupported, ReasonAdminKeyRejected
    , ReasonNoSource, ReasonInternal
    ]
    <> map naReasonCode [NaNoFiveHourLimit, NaNotSubscriptionLogin, NaUsageCreditsDisabled, NaNoCopilotAccess]
    <> map unknownReasonCode [UnknownNotReported, UnknownLimitReached ReachedRateLimit, UnknownNoDataForPeriod, UnknownUnsupportedCurrency]
    <> map reachedTypeCode
      [ReachedRateLimit, ReachedOwnerCreditsDepleted, ReachedMemberCreditsDepleted, ReachedOwnerUsageLimit, ReachedMemberUsageLimit, ReachedUnrecognized]
    <> map limitStateKey [LimitEnforced (Money 1 usd) OriginUser, LimitUnlimited, LimitNotApplicable, LimitUnknown, LimitUnavailable ReasonTimeout]
    <> map limitOriginKey [OriginLogin, OriginUser, OriginSeatTier, OriginGroup, OriginOrganization, OriginUnrecognized]
    <> map spendSourceKey [SourceMemberSession, SourceEnterpriseSpendLimits, SourceConsoleCostAnalytics]
    <> map sourceKey [SourceCodexAppServer, SourceCopilotUser, SourceClaudeSession, SourceClaudeEnterprise, SourceClaudeConsole, SourceClaudeAdmin]
    <> map metricKey [CodexFiveHour, CodexWeekly, CopilotPremium, ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]
    <> ["auth_error", "unavailable", "error", "not_applicable", "unknown", "personal", "unverified", "active_login", "configured_user_id", "live", "delayed", "zero_may_be_unavailable", "enforced_limit", "informational_budget", "period_not_calendar_month", "currency_not_usd"]

-- | Blocks introduced by @<!-- example: NAME -->@ and a fenced block.
exampleBlocks :: Text -> [(Text, Text)]
exampleBlocks = go . T.lines
  where
    go [] = []
    go (l : rest) = case T.stripPrefix "<!-- example: " l >>= T.stripSuffix " -->" of
      Just name -> case dropWhile T.null rest of
        (fence : body) | "```" `T.isPrefixOf` fence ->
          let (block, after) = break (== "```") body
          in (name, T.unlines block) : go (drop 1 after)
        _ -> (name, "<missing fenced block>") : go rest
      Nothing -> go rest

-- | The documented examples, in document order.
examples :: IO [(Text, Text)]
examples = do
  usage <- usageExample
  pure
    [ ("human", renderHuman unicodeEnv sample)
    , ("human-seat", renderHuman asciiEnv seat)
    , ("human-codex-limit-reached", renderHuman unicodeEnv [codexLimitReached])
    , ("human-codex-daily-monthly", renderHuman unicodeEnv [codexDailyMonthly])
    , ("compact", renderCompact asciiEnv sample)
    , ("compact-codex", renderCompact asciiEnv [codexLimitReached, codexDailyMonthly])
    , ("compact-failures", renderCompact asciiEnv failures)
    , ("statusline", renderStatusline sample)
    , ("statusline-seat", renderStatusline seat)
    , ("statusline-no-copilot-access", renderStatusline [assembleReport defaultConfig Copilot [answered SourceCopilotUser [(CopilotPremium, Absent (NotApplicable NaNoCopilotAccess))]]])
    , ("statusline-codex", renderStatusline [codexLimitReached, codexDailyMonthly])
    , ("statusline-failures", renderStatusline failures)
    , ("json", renderJson at sample)
    , ("json-failure", renderJson at (take 1 failures))
    , ("debug", renderDebug debugSample)
    , ("usage-error", usage)
    ]
  where
    unicodeEnv = RenderEnv at utcZone True
    asciiEnv = RenderEnv at utcZone False
    sample = [codexReport, copilotReport, claudeReport (Just 100)]
    reached = Absent (Unknown (UnknownLimitReached ReachedMemberCreditsDepleted))
    codexLimitReached =
      assembleReport defaultConfig Codex
        [ answeredFrom SourceCodexAppServer
            (snapshot [(CodexFiveHour, reached), (CodexWeekly, reached)])
              { snapPlan = Just "team"
              , snapNotes = [NoteLimitReached ReachedMemberCreditsDepleted, NoteCredits CreditsNone]
              }
        ]
    codexDailyMonthly =
      assembleReport defaultConfig Codex
        [ answered SourceCodexAppServer
            [ (CodexFiveHour, window "daily" 12 (Just (utc 2026 12 18 0 0 0)) (Just 1440))
            , (CodexWeekly, window "monthly" 34 (Just (utc 2027 1 1 0 0 0)) (Just 43200))
            ]
        ]
    seat =
      [ assembleReport defaultConfig Claude
          [ answered SourceClaudeSession
              [ (ClaudeSpend, Reported (ValueSpend (sessionSpend 12.34 (LimitEnforced (Money 500 usd) OriginLogin) ScopeUnverified)))
              ]
          ]
      ]
    failures =
      [ failedReport Codex SourceCodexAppServer FailUnavailable ReasonNotInstalled
      , failedReport Copilot SourceCopilotUser FailAuth ReasonNotLoggedIn
      , assembleReport defaultConfig Claude
          [ sourceRun SourceClaudeSession (Inapplicable NaNotSubscriptionLogin)
          , sourceRun SourceClaudeAdmin (NotContactable ReasonBillingUserIdMissing)
          ]
      ]
    debugSample =
      [ codexReport {reportSources = [SourceRun SourceCodexAppServer (Answered (snapshot [])) Fresh (Just 0.412)]}
      , (claudeReport Nothing)
          { reportSources =
              [ SourceRun SourceClaudeSession (Answered (snapshot [])) (FromCache 21) Nothing
              , SourceRun SourceClaudeConsole (Failed FailUnavailable ReasonRateLimited) Fresh (Just 0.230)
              ]
          , reportIgnored = 2
          }
      ]

-- | stderr of a run whose configuration has two errors.
usageExample :: IO Text
usageExample = do
  err <- newIORef ""
  out <- newIORef ""
  let world =
        World
          { worldEnv = \case
              "HOME" -> pure (Just "/home/user")
              _ -> pure Nothing
          , worldReadConfig = \_ ->
              pure (ConfigBytes (BC.pack "[providers.claude]\nmode = \"team\"\n\n[providers.claude.billing]\nmonthly_budget_usd = 100.0\n"))
          , worldNow = pure at
          , worldZone = pure utcZone
          , worldStdoutIsTerminal = pure False
          , worldOut = \t -> modifyIORef' out (<> t)
          , worldErr = \t -> modifyIORef' err (<> t)
          , worldFetch = \_ _ _ -> assertFailure "fetched"
          }
  code <- App.run world []
  code @?= 2
  readIORef out >>= (@?= "")
  readIORef err

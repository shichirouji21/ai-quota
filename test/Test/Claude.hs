-- | Claude: locations, parsing, normalization, and the session job against
-- recording fake seams.
module Test.Claude (tests) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.List (isInfixOf)
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime)
import GHC.Clock (getMonotonicTime)
import Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), SocketType (Stream), bind, close, defaultProtocol, socket, socketPort, tupleToHostAddress)
import Control.Exception (bracket)
import System.Exit (ExitCode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Nokori.App (ConfigRead (..), World (..))
import qualified Nokori.App as App
import Nokori.Cache
import Nokori.Config (ClaudeMode (..), decodeConfig)
import Nokori.Coordinator
import Nokori.Model
import Nokori.Money (Money (..), usd)
import Nokori.Provider.Claude
import Nokori.Provider.Json (parseObject)
import Nokori.Seam.Files
import Nokori.Seam.Http
import Nokori.Seam.Process
import Nokori.Sources (Seams (..), buildJobs)
import Test.Http (loopback, respond, withRecordingServer)
import Test.Support

tests :: TestTree
tests =
  testGroup
    "claude"
    [ testGroup "locations" locationTests
    , testGroup "parsing" parsingTests
    , testGroup "normalization" normalizationTests
    , testGroup "session job" jobTests
    , testGroup "wiring" wiringTests
    ]

-- ---------------------------------------------------------------------------
-- Locations

locationTests :: [TestTree]
locationTests =
  [ testCase "the default Keychain item" $ keychainService Nothing Nothing @?= "Claude Code-credentials"
  , testCase "CLAUDE_CONFIG_DIR adds the hash of the directory" $
      keychainService Nothing (Just "/tmp/claude-a") @?= "Claude Code-credentials-f6bf8f9d"
  , testCase "the directory is hashed in NFC form" $
      keychainService Nothing (Just "/Users/re\x0301\&sume\x0301\&/.claude") @?= "Claude Code-credentials-0c6649b6"
  , testCase "a set secure-storage directory wins" $
      keychainService (Just "/x") (Just "/tmp/claude-a") @?= "Claude Code-credentials-b3d1db31"
  , testCase "an empty secure-storage directory means no suffix" $
      keychainService (Just "") (Just "/tmp/claude-a") @?= "Claude Code-credentials"
  , testCase "an empty CLAUDE_CONFIG_DIR means no suffix" $ keychainService Nothing (Just "") @?= "Claude Code-credentials"
  , testCase "default locations" $
      resolveClaudeEnv (env [("HOME", "/h")])
        @?= Just (ClaudeEnv "/h/.claude" "/h/.claude.json" "/h/.claude/.credentials.json" "Claude Code-credentials" [])
  , testCase "CLAUDE_CONFIG_DIR moves all three" $
      resolveClaudeEnv (env [("HOME", "/h"), ("CLAUDE_CONFIG_DIR", "/tmp/claude-a")])
        @?= Just (ClaudeEnv "/tmp/claude-a" "/tmp/claude-a/.claude.json" "/tmp/claude-a/.credentials.json" "Claude Code-credentials-f6bf8f9d" ["CLAUDE_CONFIG_DIR"])
  , testCase "override names, sorted; empty values do not count" $
      fmap claudeOverrides (resolveClaudeEnv (env [("HOME", "/h"), ("CLAUDE_CODE_OAUTH_TOKEN", "x"), ("ANTHROPIC_API_KEY", "y"), ("ANTHROPIC_AUTH_TOKEN", "")]))
        @?= Just ["ANTHROPIC_API_KEY", "CLAUDE_CODE_OAUTH_TOKEN"]
  , testCase "no home and no configuration directory" $ resolveClaudeEnv (env []) @?= Nothing
  ]
  where
    env kvs v = lookup v kvs

-- ---------------------------------------------------------------------------
-- Parsing

identityJson :: ByteString
identityJson =
  "{\"numStartups\":3,\"oauthAccount\":{\"accountUuid\":\"CANARY-ACCOUNT-1\",\"organizationUuid\":\"CANARY-ORG-1\",\"emailAddress\":\"canary.alice@example.com\",\"organizationType\":\"claude_max\",\"planDisplayName\":\"Ultra\",\"organizationRateLimitTier\":\"default_claude_max_20x\",\"organizationName\":\"CANARY Org Name\",\"displayName\":\"CANARY Person\"}}"

authJson :: ByteString
authJson =
  "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"apiProvider\":\"firstParty\",\"email\":\"canary.alice@example.com\",\"orgId\":\"CANARY-ORG-1\",\"orgName\":\"CANARY Org Name\",\"subscriptionType\":\"max\",\"planTier\":\"max_20x\"}"

credentialJson :: ByteString
credentialJson =
  "{\"claudeAiOauth\":{\"accessToken\":\"CANARY-TOKEN-sk-ant-oat01-abc\",\"refreshToken\":\"CANARY-REFRESH\",\"expiresAt\":4102444800000,\"subscriptionType\":\"max\",\"rateLimitTier\":\"default_claude_max_20x\"},\"mcpOAuth\":{}}"

parsingTests :: [TestTree]
parsingTests =
  [ testCase "identity" $ do
      let i = parseIdentity identityJson
      fmap (\x -> (identityAccount x, identityOrganization x, identityPlanName x)) i @?= Just ("CANARY-ACCOUNT-1", "CANARY-ORG-1", Just "Ultra")
  , testCase "identity without ids is Nothing" $ do
      isNothing (parseIdentity "{\"oauthAccount\":{\"accountUuid\":\"a\"}}") @?= True
      isNothing (parseIdentity "{\"oauthAccount\":{\"accountUuid\":\"\",\"organizationUuid\":\"o\"}}") @?= True
      isNothing (parseIdentity "{}") @?= True
      isNothing (parseIdentity "not json") @?= True
  , testCase "auth status" $
      fmap (\a -> (authLoggedIn a, authMethod a, authSubscription a)) (parseAuthStatus authJson) @?= Just (True, Just "claude.ai", Just "max")
  , testCase "credential" $ do
      let c = parseCredential credentialJson
      fmap (\x -> (credentialExpiresAt x, credentialTier x)) c @?= Just (Just (utc 2100 1 1 0 0 0), Just "default_claude_max_20x")
  , testCase "a credential without a usable token is Nothing" $ do
      isNothing (parseCredential "{\"claudeAiOauth\":{\"accessToken\":\"\"}}") @?= True
      isNothing (parseCredential "{\"claudeAiOauth\":{\"accessToken\":\"two words\"}}") @?= True
      isNothing (parseCredential "{\"claudeAiOauth\":{\"accessToken\":\"line\\nbreak\"}}") @?= True
      isNothing (parseCredential "{\"apiKey\":\"x\"}") @?= True
  ]

-- ---------------------------------------------------------------------------
-- Normalization

ultra, team, individual :: UsageContext
ultra = UsageContext True True True (Just "Ultra")
individual = UsageContext False True True (Just "Pro")
team = UsageContext False False True (Just "Team")

norm :: UsageContext -> ByteString -> IO Snapshot
norm ctx bytes = maybe (assertFailure "not an object") (pure . normalizeUsage at ctx) (parseObject bytes)

fixture :: FilePath -> IO ByteString
fixture f = BS.readFile ("test/fixtures/claude/" <> f)

window' :: T.Text -> Rational -> Maybe UTCTime -> Integer -> MetricState
window' n u r m = Reported (ValueWindow (Window n (mkPercent u) r (Just m)))

normalizationTests :: [TestTree]
normalizationTests =
  [ testCase "the observed Ultra shape: no five-hour limit, weekly, Fable inside it, usage credits off" $ do
      s <- fixture "oauth_usage_ultra.json" >>= norm ultra
      let reset = Just (utc 2026 12 19 8 0 0)
      snapMetrics s
        @?= [ (ClaudeFiveHour, Absent (NotApplicable NaNoFiveHourLimit))
            , (ClaudeWeekly, window' "weekly" 54 reset 10080)
            , (ClaudeFableWeekly, window' "weekly (Fable)" 12 reset 10080)
            , (ClaudeSpend, Absent (NotApplicable NaUsageCreditsDisabled))
            ]
      (snapPlan s, snapIgnored s) @?= (Just "Ultra", 0)
  , testCase "the same answer on a login not known to be Ultra leaves five-hour unknown" $ do
      s <- fixture "oauth_usage_ultra.json" >>= norm individual
      lookup ClaudeFiveHour (snapMetrics s) @?= Nothing
  , testCase "an unrecognized limit kind: five-hour unknown, the entry counted" $ do
      s <- norm ultra "{\"limits\":[{\"kind\":\"weekly_all\",\"percent\":1},{\"kind\":\"session_5h\",\"percent\":40}]}"
      (lookup ClaudeFiveHour (snapMetrics s), snapIgnored s) @?= (Nothing, 1)
  , testCase "no limits listed: five-hour unknown even on Ultra" $ do
      s <- norm ultra "{\"five_hour\":null,\"seven_day\":{\"utilization\":5},\"limits\":[]}"
      lookup ClaudeFiveHour (snapMetrics s) @?= Nothing
  , testCase "a reported five-hour window wins" $ do
      s <- norm ultra "{\"five_hour\":{\"utilization\":27,\"resets_at\":\"2026-09-02T18:20:00+00:00\"},\"limits\":[{\"kind\":\"weekly_all\",\"percent\":1}]}"
      lookup ClaudeFiveHour (snapMetrics s) @?= Just (window' "5h" 27 (Just (utc 2026 9 2 18 20 0)) 300)
  , testCase "the baseline individual fixture" $ do
      s <- fixture "oauth_usage_individual.json" >>= norm individual
      let weeklyReset = Just (utc 2026 9 6 0 0 0)
      snapMetrics s
        @?= [ (ClaudeFiveHour, window' "5h" 27 (Just (utc 2026 9 2 18 20 0)) 300)
            , (ClaudeWeekly, window' "weekly" 54 weeklyReset 10080)
            , (ClaudeOtherWeekly "sonnet", window' "weekly (sonnet)" 12 weeklyReset 10080)
            , (ClaudeSpend, Absent (Unknown UnknownNotReported))
            ]
  , testCase "the baseline team fixture: no windows; $12.34 of $500.00 enforced, scope not verified" $ do
      s <- fixture "oauth_usage_team.json" >>= norm team
      snapMetrics s
        @?= [ ( ClaudeSpend
              , Reported
                  ( ValueSpend
                      Spend
                        { spendAmount = Money 12.34 usd
                        , spendSource = SourceMemberSession
                        , spendSelectedBy = SelectedByActiveLogin
                        , spendScope = ScopeUnverified
                        , spendPeriod = Nothing
                        , spendLimit = LimitEnforced (Money 500 usd) OriginLogin
                        , spendDataAsOf = at
                        , spendFreshness = FreshnessLive
                        , spendNotes = []
                        }
                  )
              )
            ]
      assertBool "codename keys with values are counted" (snapIgnored s >= 1)
  , testCase "extra_usage alone, enabled: exact minor units, enforced limit" $ do
      s <- norm individual "{\"extra_usage\":{\"is_enabled\":true,\"monthly_limit\":50000,\"used_credits\":1234.5,\"currency\":\"USD\",\"decimal_places\":2}}"
      fmap spendOf (lookup ClaudeSpend (snapMetrics s)) @?= Just (Just (Money 12.345 usd, LimitEnforced (Money 500 usd) OriginLogin, ScopePersonal))
  , testCase "extra_usage disabled is not applicable" $ do
      s <- norm individual "{\"extra_usage\":{\"is_enabled\":false,\"used_credits\":10}}"
      lookup ClaudeSpend (snapMetrics s) @?= Just (Absent (NotApplicable NaUsageCreditsDisabled))
  , testCase "spend wins over extra_usage" $ do
      s <- norm individual "{\"spend\":{\"enabled\":false},\"extra_usage\":{\"is_enabled\":true,\"used_credits\":10,\"monthly_limit\":20}}"
      lookup ClaudeSpend (snapMetrics s) @?= Just (Absent (NotApplicable NaUsageCreditsDisabled))
  , testCase "spend with a null limit: limit unknown" $ do
      s <- norm individual "{\"spend\":{\"enabled\":true,\"used\":{\"amount_minor\":4128,\"currency\":\"USD\",\"exponent\":2},\"limit\":null}}"
      fmap spendOf (lookup ClaudeSpend (snapMetrics s)) @?= Just (Just (Money 41.28 usd, LimitUnknown, ScopePersonal))
  , testCase "an absurd amount is unknown, not a number" $ do
      s <- norm individual "{\"spend\":{\"enabled\":true,\"used\":{\"amount_minor\":1e999999999,\"currency\":\"USD\",\"exponent\":2}}}"
      lookup ClaudeSpend (snapMetrics s) @?= Just (Absent (Unknown UnknownNotReported))
  , testCase "limits[] takes precedence over the legacy keys" $ do
      s <- norm individual "{\"seven_day\":{\"utilization\":54},\"seven_day_sonnet\":{\"utilization\":9},\"limits\":[{\"kind\":\"weekly_all\",\"percent\":40},{\"kind\":\"weekly_scoped\",\"scope_key\":\"sonnet\",\"percent\":7,\"scope\":{\"model\":{\"display_name\":\"Sonnet 5\"}}}]}"
      [(m, nameOf st, pctOf st) | (m, st) <- snapMetrics s, m /= ClaudeSpend]
        @?= [(ClaudeWeekly, "weekly", 40), (ClaudeOtherWeekly "sonnet", "weekly (Sonnet 5)", 7)]
  , testCase "a display name outside the grammar is replaced" $ do
      s <- norm individual "{\"limits\":[{\"kind\":\"weekly_scoped\",\"scope_key\":\"x\",\"percent\":1,\"scope\":{\"model\":{\"display_name\":\"<b>CANARY</b>\"}}}]}"
      [nameOf st | (_, st) <- snapMetrics s, isWindow st] @?= ["weekly (x)"]
  , testCase "Fable is never added to the weekly allowance" $ do
      s <- fixture "oauth_usage_ultra.json" >>= norm ultra
      [pctOf st | (ClaudeWeekly, st) <- snapMetrics s] @?= [54]
  ]
  where
    spendOf = \case
      Reported (ValueSpend sp) -> Just (spendAmount sp, spendLimit sp, spendScope sp)
      _ -> Nothing
    nameOf = \case
      Reported (ValueWindow w) -> windowName w
      _ -> "?"
    pctOf = \case
      Reported (ValueWindow w) -> percentValue (windowUsed w)
      _ -> -1
    isWindow = \case
      Reported (ValueWindow _) -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- The session job against fakes

data Fake = Fake
  { fakeCalls :: IORef [Spec]
  , fakeRequests :: IORef [Request]
  , fakeMdat :: IORef (Maybe ByteString)
  , fakeAuth :: IORef (Either Failure ByteString)
  , fakeCredential :: IORef (Maybe ByteString)
  , fakeResponse :: IORef (Either HttpFailure Response)
  , fakeFiles :: IORef [(FilePath, ByteString)]
  , fakeStamps :: IORef [(FilePath, Stamp)]
  , fakeEntries :: IORef [(SourceId, Entry)]
  }

newFake :: IO Fake
newFake = do
  usage <- fixture "oauth_usage_ultra.json"
  Fake
    <$> newIORef []
    <*> newIORef []
    <*> newIORef (Just "    \"mdat\"<timedate>=0x32303236313231373135333030305A00  \"20261217153000Z\\000\"")
    <*> newIORef (Right authJson)
    <*> newIORef (Just credentialJson)
    <*> newIORef (Right (Response 200 usage))
    <*> newIORef [("/h/.claude.json", identityJson), ("/h/.claude/.credentials.json", credentialJson)]
    <*> newIORef [("/h/.claude/.credentials.json", Stamp 1 2 3 4)]
    <*> newIORef []

seams :: Fake -> Bool -> ClaudeSeams
seams f darwin =
  ClaudeSeams
    { seamProcesses = Processes {capture = cap, session = \_ _ _ -> pure (Left SpawnRefused)}
    , seamFiles = Files rd st
    , seamHttp = pure (Http (\r -> modifyIORef' (fakeRequests f) (<> [r]) >> readIORef (fakeResponse f)))
    , seamClock = pure at
    , seamDarwin = darwin
    , seamRemoveEnv = ["MY_ADMIN_KEY"]
    }
  where
    cap sp _ = do
      modifyIORef' (fakeCalls f) (<> [sp])
      case specProgram sp of
        "/usr/bin/security"
          | "-w" `elem` specArgs sp -> maybe (Right (Captured (ExitFailure 44) "" "")) (\c -> Right (Captured ExitSuccess c "")) <$> readIORef (fakeCredential f)
          | otherwise ->
              maybe (Right (Captured (ExitFailure 44) "" "")) (\m -> Right (Captured ExitSuccess ("keychain: \"/CANARY/login.keychain-db\"\n" <> m <> "\n    \"acct\"<blob>=\"CANARY-USER\"\n") "")) <$> readIORef (fakeMdat f)
        "claude" -> fmap (\b -> Captured ExitSuccess b "") <$> readIORef (fakeAuth f)
        _ -> pure (Left ProgramNotFound)
    rd p _ = maybe FileMissing FileContent . lookup p <$> readIORef (fakeFiles f)
    st p = lookup p <$> readIORef (fakeStamps f)

cacheOf :: Fake -> CacheFiles
cacheOf f =
  CacheFiles
    { loadEntry = \src -> lookup src <$> readIORef (fakeEntries f)
    , saveEntry = \e -> modifyIORef' (fakeEntries f) (\es -> (entrySource e, e) : filter ((/= entrySource e) . fst) es)
    }

defaultEnv :: [(String, String)] -> ClaudeEnv
defaultEnv extra = maybe (error "env") id (resolveClaudeEnv (\v -> lookup v (("HOME", "/h") : extra)))

-- | One run of the session source; the run, the program calls and the
-- requests it made.
runOnce :: Fake -> Bool -> ClaudeEnv -> ClaudeMode -> UTCTime -> IO (SourceRun, [Spec], [Request])
runOnce f darwin env mode now = do
  writeIORef (fakeCalls f) []
  writeIORef (fakeRequests f) []
  job <- sessionJob (seams f darwin) env mode True
  t0 <- getMonotonicTime
  rs <- runJobs (pure now) (Just (cacheOf f)) (t0 + 5) [job]
  calls <- readIORef (fakeCalls f)
  reqs <- readIORef (fakeRequests f)
  case rs of
    [r] -> pure (r, calls, reqs)
    _ -> assertFailure "one run" >> error "unreachable"

programs :: [Spec] -> [String]
programs = map (\s -> unwords (specProgram s : specArgs s))

answeredRun :: SourceRun -> Bool
answeredRun r = case runOutcome r of
  Answered _ -> True
  _ -> False

jobTests :: [TestTree]
jobTests =
  [ testCase "a miss on macOS: one Keychain metadata read, auth status, the secret, one GET" $ do
      f <- newFake
      (r, calls, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      assertBool (show (runOutcome r)) (answeredRun r)
      programs calls
        @?= [ "/usr/bin/security find-generic-password -s Claude Code-credentials"
            , "claude auth status --json"
            , "/usr/bin/security find-generic-password -s Claude Code-credentials -w"
            , "/usr/bin/security find-generic-password -s Claude Code-credentials"
            ]
      map requestPath reqs @?= ["/api/oauth/usage"]
      map (lookup "anthropic-beta" . requestHeaders) reqs @?= [Just "oauth-2025-04-20"]
      map (lookup "user-agent" . requestHeaders) reqs @?= [Just "nokori-meter/1.0.0"]
      map (lookup "authorization" . requestHeaders) reqs @?= [Just "Bearer CANARY-TOKEN-sk-ant-oat01-abc"]
      assertBool "the admin key variable is removed from every child" (all (("MY_ADMIN_KEY" `elem`) . specRemoveEnv) calls)
  , testCase "a hit on macOS: exactly one metadata read; no -w, no auth status, no HTTP" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      (r, calls, reqs) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 10 at)
      runCache r @?= FromCache 10
      programs calls @?= ["/usr/bin/security find-generic-password -s Claude Code-credentials"]
      reqs @?= []
  , testCase "a changed Keychain modification date misses (the unchanged case hits)" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      (same, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 5 at)
      writeIORef (fakeMdat f) (Just "    \"mdat\"<timedate>=0x32  \"20261218090000Z\\000\"")
      (changed, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 10 at)
      (runCache same, runCache changed, length reqs) @?= (FromCache 5, Fresh, 1)
  , testCase "no Keychain item: credential_unavailable, nothing cached, no secret read" $ do
      f <- newFake
      writeIORef (fakeMdat f) Nothing
      (r, calls, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      runOutcome r @?= Failed FailUnavailable ReasonCredentialUnavailable
      assertBool "no -w" (not (any ("-w" `elem`) (map specArgs calls)))
      (reqs, programs calls) @?= ([], ["/usr/bin/security find-generic-password -s Claude Code-credentials", "/usr/bin/security find-generic-password -s Claude Code-credentials"])
      readIORef (fakeEntries f) >>= (@?= []) . map fst
  , testCase "account, organization and plan changes each miss" $
      forM_ [("accountUuid", "CANARY-ACCOUNT-2"), ("organizationUuid", "CANARY-ORG-2"), ("planDisplayName", "Max")] $ \(key, value) -> do
        f <- newFake
        _ <- runOnce f True (defaultEnv []) ModeSubscription at
        modifyIORef' (fakeFiles f) (map (\(p, b) -> (p, if p == "/h/.claude.json" then replaceValue key value b else b)))
        (r, _, _) <- runOnce f True (defaultEnv []) ModeSubscription (addUTCTime 5 at)
        runCache r @?= Fresh
  , testCase "environments that differ in one override share no entry" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      (r, _, _) <- runOnce f True (defaultEnv [("ANTHROPIC_API_KEY", "x")]) ModeAuto (addUTCTime 5 at)
      runCache r @?= Fresh
  , testCase "a method change that leaves every input unchanged is seen after the TTL" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":true,\"authMethod\":\"api_key\"}")
      (within, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 45 at)
      (after, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 46 at)
      (runCache within, runOutcome after) @?= (FromCache 45, Inapplicable NaNotSubscriptionLogin)
  , testCase "an identity that cannot be established: no request, not cached" $ do
      f <- newFake
      modifyIORef' (fakeFiles f) (filter ((/= "/h/.claude.json") . fst))
      (r, calls, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, calls, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [], [])
  , testCase "auth status naming another organization: no request" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"OTHER\",\"subscriptionType\":\"max\"}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "auth status naming another email: no request" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"CANARY-ORG-1\",\"email\":\"bob@example.com\"}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "not logged in is auth_error" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":false,\"authMethod\":\"none\"}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonNotLoggedIn, [])
  , testCase "another login method is not applicable, and that verdict is cached" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":true,\"authMethod\":\"api_key\"}")
      (r1, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, calls2, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      (runOutcome r1, reqs, runOutcome r2, runCache r2, length calls2) @?= (Inapplicable NaNotSubscriptionLogin, [], Inapplicable NaNotSubscriptionLogin, FromCache 1, 1)
  , testCase "claude not installed is unavailable" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Left ProgramNotFound)
      (r, _, _) <- runOnce f True (defaultEnv []) ModeAuto at
      runOutcome r @?= Failed FailUnavailable ReasonNotInstalled
  , testCase "mode subscription starts no auth status and needs no claude" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Left ProgramNotFound)
      (r, calls, _) <- runOnce f True (defaultEnv []) ModeSubscription at
      assertBool (show (runOutcome r)) (answeredRun r)
      assertBool "no claude" ("claude auth status --json" `notElem` programs calls)
  , testCase "an expired credential: credential_expired, no request" $ do
      f <- newFake
      writeIORef (fakeCredential f) (Just "{\"claudeAiOauth\":{\"accessToken\":\"t\",\"expiresAt\":1000,\"subscriptionType\":\"max\",\"rateLimitTier\":\"default_claude_max_20x\"}}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonCredentialExpired, [])
  , testCase "a credential of another plan than the identity: no request" $ do
      f <- newFake
      writeIORef (fakeCredential f) (Just "{\"claudeAiOauth\":{\"accessToken\":\"t\",\"subscriptionType\":\"pro\",\"rateLimitTier\":\"default_claude_pro\"}}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "a missing Keychain secret is not logged in" $ do
      f <- newFake
      writeIORef (fakeCredential f) Nothing
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonNotLoggedIn, [])
  , testCase "short deadlines: 5 s for auth status and for each Keychain read" $
      map limitSeconds [authStatusLimits, keychainLimits] @?= [5, 5]
  , testCase "HTTP answers and failures" $ do
      let cases =
            [ (Right (Response 401 "CANARY-BODY"), Failed FailAuth ReasonAuthRejected)
            , (Right (Response 403 ""), Failed FailAuth ReasonAuthRejected)
            , (Right (Response 429 ""), Failed FailUnavailable ReasonRateLimited)
            , (Right (Response 503 ""), Failed FailUnavailable (ReasonServerError 503))
            , (Right (Response 404 ""), Failed FailError (ReasonHttpStatus 404))
            , (Right (Response 200 "<html>"), Failed FailError ReasonProtocolError)
            , (Left HttpTimeout, Failed FailUnavailable ReasonTimeout)
            , (Left HttpNetwork, Failed FailUnavailable ReasonNetworkError)
            , (Left HttpTrustUnavailable, Failed FailUnavailable ReasonTlsTrustUnavailable)
            , (Left HttpTooLarge, Failed FailError ReasonResponseTooLarge)
            ]
      forM_ cases $ \(resp, want) -> do
        f <- newFake
        writeIORef (fakeResponse f) resp
        (r, calls, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
        runOutcome r @?= want
        -- no retry and no fallback program after a failed request
        (length reqs, programs calls)
          @?= ( 1
              , [ "/usr/bin/security find-generic-password -s Claude Code-credentials"
                , "claude auth status --json"
                , "/usr/bin/security find-generic-password -s Claude Code-credentials -w"
                , "/usr/bin/security find-generic-password -s Claude Code-credentials"
                ]
              )
        -- nothing is cached, except the marker after a 429
        stored <- map fst <$> readIORef (fakeEntries f)
        stored @?= [SourceClaudeSession | want == Failed FailUnavailable ReasonRateLimited]
  , testCase "on Linux: no process for the state; the credentials file's stamp is in the fingerprint" $ do
      f <- newFake
      (r1, calls1, _) <- runOnce f False (defaultEnv []) ModeSubscription at
      (r2, calls2, _) <- runOnce f False (defaultEnv []) ModeSubscription (addUTCTime 5 at)
      writeIORef (fakeStamps f) [("/h/.claude/.credentials.json", Stamp 1 2 3 99)]
      (r3, _, _) <- runOnce f False (defaultEnv []) ModeSubscription (addUTCTime 10 at)
      assertBool (show (runOutcome r1)) (answeredRun r1)
      (calls1, calls2, runCache r2, runCache r3) @?= ([], [], FromCache 5, Fresh)
  , testCase "with CLAUDE_CONFIG_DIR only the derived Keychain item is read" $ do
      f <- newFake
      modifyIORef' (fakeFiles f) (("/tmp/claude-a/.claude.json", identityJson) :)
      (_, calls, _) <- runOnce f True (defaultEnv [("CLAUDE_CONFIG_DIR", "/tmp/claude-a")]) ModeAuto at
      let keychain = filter ("security" `isInfixOf`) (programs calls)
      assertBool "the Keychain was read (control)" (length keychain == 3)
      assertBool (show keychain) (all ("Claude Code-credentials-f6bf8f9d" `isInfixOf`) keychain)
  , testCase "no canary from the identity, the credential or the Keychain output reaches the result" $ do
      f <- newFake
      (r, _, _) <- runOnce f True (defaultEnv []) ModeAuto at
      entries <- readIORef (fakeEntries f)
      let shown = show (runOutcome r) <> concatMap (show . snd) entries
      assertBool "no canary" (not ("CANARY" `isInfixOf` shown) && not ("alice" `isInfixOf` shown))
      assertBool "an entry was stored" (isJust (lookup SourceClaudeSession entries))
  ]
  where
    replaceValue key value bytes =
      let (a, b) = BS.breakSubstring ("\"" <> key <> "\":\"") bytes
          rest = BS.drop (BS.length key + 4) b
          (_, after) = BS.breakSubstring "\"" rest
      in a <> "\"" <> key <> "\":\"" <> value <> after

-- ---------------------------------------------------------------------------
-- The whole program with the real sources and coordinator, fake seams

-- | Run nokori in-process: the given configuration and environment, the
-- fakes for processes, files and HTTP. Output, stderr and exit code.
runProgram :: Fake -> BS.ByteString -> [(String, String)] -> [String] -> IO (Int, BS.ByteString, BS.ByteString)
runProgram f = runProgramWith f (seamHttp (seams f True))

-- | The same with another HTTP seam (the real one, against loopback).
runProgramWith :: Fake -> IO Http -> BS.ByteString -> [(String, String)] -> [String] -> IO (Int, BS.ByteString, BS.ByteString)
runProgramWith f http config envs args = do
  out <- newIORef ""
  err <- newIORef ""
  let cs = seams f True
      srcSeams = Seams (seamProcesses cs) (seamFiles cs) http (`lookup` (("HOME", "/h") : envs)) (pure at) True
      fetch cfg noCache providers = do
        jobs <- buildJobs srcSeams cfg providers
        t0 <- getMonotonicTime
        runs <- runJobs (pure at) (if noCache then Nothing else Just (cacheOf f)) (t0 + 5) (concatMap snd jobs)
        let regroup [] _ = []
            regroup ((p, js) : rest) rs = let (mine, others) = splitAt (length js) rs in (p, mine) : regroup rest others
        pure (regroup jobs runs)
      world =
        World
          { worldEnv = \v -> pure (lookup v (("HOME", "/h") : envs))
          , worldReadConfig = \_ -> pure (ConfigBytes config)
          , worldNow = pure at
          , worldZone = pure utcZone
          , worldStdoutIsTerminal = pure False
          , worldOut = \t -> modifyIORef' out (<> TE.encodeUtf8 t)
          , worldErr = \t -> modifyIORef' err (<> TE.encodeUtf8 t)
          , worldFetch = fetch
          }
  code <- App.run world (map T.pack args)
  (,,) code <$> readIORef out <*> readIORef err

claudeOnly :: BS.ByteString
claudeOnly = "[providers.codex]\nenabled = false\n[providers.copilot]\nenabled = false\n"

wiringTests :: [TestTree]
wiringTests =
  [ testCase "canaries reach the Claude source and leave through no format, stderr or cache entry" $ do
      f <- newFake
      usage <- fixture "oauth_usage_ultra.json"
      let usage' = BC.init (BC.dropWhileEnd (`elem` (" \n" :: String)) usage) <> ",\"CANARY_CODENAME\":{\"secret\":\"CANARY-VALUE\"},\"limits_extra\":\"canary.alice@example.com\"}"
      writeIORef (fakeResponse f) (Right (Response 200 usage'))
      runs <- mapM (runProgram f claudeOnly [] . (<> ["--debug"])) [[], ["--json"], ["--compact"], ["--statusline"]]
      mapM_ (\(code, _, _) -> code @?= 0) runs
      entries <- readIORef (fakeEntries f)
      let texts = concat [[o, e] | (_, o, e) <- runs] <> map (encodeEntry . snd) entries
          canaries = ["CANARY", "canary", "alice", "sk-ant"]
      assertBool "an entry was cached" (not (null entries))
      -- the canaries were in what the source received
      received <- (<>) <$> pure usage' <*> pure (identityJson <> credentialJson <> authJson)
      [c | c <- canaries, c `BS.isInfixOf` received] @?= canaries
      [c | c <- canaries, any (c `BS.isInfixOf`) texts] @?= []
  , testCase "Claude disabled: no process, no file, no request" $ do
      f <- newFake
      (code, _, _) <- runProgram f "[providers.claude]\nenabled = false\n[providers.codex]\nenabled = false\n" [] ["--provider", "copilot", "--no-cache"]
      calls <- readIORef (fakeCalls f)
      reqs <- readIORef (fakeRequests f)
      (code, [c | c <- programs calls, "security" `isInfixOf` c || "claude" `isInfixOf` c], reqs) @?= (1, [], [])
      programs calls @?= ["gh api /copilot_internal/user -H Accept: application/json"]
  , testCase "admin billing that cannot be contacted: spend unavailable naming the variable; the windows still answer" $ do
      f <- newFake
      (code, out, _) <- runProgram f (claudeOnly <> "[providers.claude]\nmode = \"enterprise\"\n[providers.claude.billing]\nadmin_key_env = \"MY_ADMIN_KEY\"\nuser_id = \"user_01\"\n") [] ["--json"]
      code @?= 0
      assertBool (BC.unpack out) ("billing_key_unset" `BS.isInfixOf` out && "environment variable MY_ADMIN_KEY is not set" `BS.isInfixOf` out)
      reqs <- readIORef (fakeRequests f)
      map requestPath reqs @?= ["/api/oauth/usage"]
  , testCase "only admin spend wanted: the session source is not started" $ do
      f <- newFake
      let cfg = claudeOnly <> "[providers.claude]\nmode = \"console\"\nfive_hour = false\nweekly = false\nfable_weekly = false\nother_weekly = false\n[providers.claude.billing]\nadmin_key_env = \"MY_ADMIN_KEY\"\n"
      (_, out, _) <- runProgram f cfg [] ["--statusline"]
      calls <- readIORef (fakeCalls f)
      (calls, out) @?= ([], "claude unavail\n")
  , testCase "real HTTP failures of a request carrying the token expose nothing" $ do
      -- an error answer that echoes the request (token included), a server
      -- error doing the same, garbage, and a refused connection
      let echo status req = respond status ("{\"error\":\"CANARY " <> req <> "\"}") req
      refused <- bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        fromIntegral <$> socketPort sock
      forM_ [Just (echo 401), Just (echo 503), Just (\req -> respond 200 ("<html>CANARY " <> req) req), Nothing] $ \handler -> do
        let withServer act = case handler of
              Just h -> withRecordingServer h (\port _ reqs -> act port (Just reqs))
              Nothing -> act refused Nothing
        withServer $ \port reqs -> do
          f <- newFake
          runs <- mapM (\a -> runProgramWith f (newHttpFor defaultHttpLimits (loopback port) Nothing) claudeOnly [] (a <> ["--debug", "--no-cache"])) [[], ["--json"], ["--compact"], ["--statusline"]]
          case reqs of
            Just r -> readIORef r >>= \rs -> assertBool "the token reached the server (control)" (any ("Bearer CANARY-TOKEN" `BS.isInfixOf`) rs)
            Nothing -> pure ()
          let texts = concat [[o, e] | (_, o, e) <- runs]
          [c | c <- ["CANARY", "canary", "alice", "Bearer"], any (c `BS.isInfixOf`) texts] @?= []
          mapM_ (\(code, _, _) -> code @?= 1) runs
  , testCase "the configuration used by these tests is valid" $
      either (assertFailure . show) (const (pure ())) (decodeConfig claudeOnly)
  ]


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
  [ testCase "the default Keychain item" $ keychainService Nothing Nothing @?= Just "Claude Code-credentials"
  , testCase "CLAUDE_CONFIG_DIR adds the hash of the directory" $
      keychainService Nothing (Just "/tmp/claude-a") @?= Just "Claude Code-credentials-f6bf8f9d"
  , testCase "the directory is hashed in NFC form" $
      keychainService Nothing (Just "/Users/re\x0301\&sume\x0301\&/.claude") @?= Just "Claude Code-credentials-0c6649b6"
  , testCase "a set secure-storage directory wins" $
      keychainService (Just "/x") (Just "/tmp/claude-a") @?= Just "Claude Code-credentials-b3d1db31"
  , testCase "a set but empty secure-storage directory: no item can be named, never the default" $
      keychainService (Just "") (Just "/tmp/claude-a") @?= Nothing
  , testCase "a set but empty CLAUDE_CONFIG_DIR: no item can be named, never the default" $ keychainService Nothing (Just "") @?= Nothing
  , testCase "default locations" $
      resolveClaudeEnv (env [("HOME", "/h")])
        @?= Just (ClaudeEnv "/h/.claude" "/h/.claude.json" "/h/.claude/.credentials.json" (Just "Claude Code-credentials") [])
  , testCase "CLAUDE_CONFIG_DIR moves all three" $
      resolveClaudeEnv (env [("HOME", "/h"), ("CLAUDE_CONFIG_DIR", "/tmp/claude-a")])
        @?= Just (ClaudeEnv "/tmp/claude-a" "/tmp/claude-a/.claude.json" "/tmp/claude-a/.credentials.json" (Just "Claude Code-credentials-f6bf8f9d") ["CLAUDE_CONFIG_DIR"])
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
      fmap (fmap (\x -> (identityAccount x, identityOrganization x, identityPlanName x))) i @?= Just (Just (Just "CANARY-ACCOUNT-1", Just "CANARY-ORG-1", Just "Ultra"))
  , testCase "no oauthAccount is an absent login, not a parse failure" $
      map (fmap isJust . parseIdentity) ["{}", "{\"oauthAccount\":null}", "{\"numStartups\":1}"] @?= replicate 3 (Just False)
  , testCase "missing or empty ids are kept as absent" $
      fmap (fmap (\x -> (identityAccount x, identityOrganization x))) (parseIdentity "{\"oauthAccount\":{\"accountUuid\":\"\",\"organizationUuid\":\"o\"}}") @?= Just (Just (Nothing, Just "o"))
  , testCase "state that does not parse is Nothing" $
      map (isNothing . parseIdentity) ["not json", "[1]", "{\"oauthAccount\":5}", "{\"oauthAccount\":\"x\"}"] @?= replicate 4 True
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
ultra = UsageContext True True (Just "Ultra")
individual = UsageContext False True (Just "Pro")
team = UsageContext False False (Just "Team")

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
  , testCase "a five_hour that is present but unusable stays unknown, even on Ultra" $
      forM_ ["{\"utilization\":null}", "\"x\"", "{}", "7"] $ \v -> do
        st <- norm ultra ("{\"five_hour\":" <> v <> ",\"limits\":[{\"kind\":\"weekly_all\",\"percent\":1}]}")
        lookup ClaudeFiveHour (snapMetrics st) @?= Nothing
  , testCase "null or absent five_hour with every limit recognized: not applicable (control)" $
      forM_ ["\"five_hour\":null,", ""] $ \v -> do
        st <- norm ultra ("{" <> v <> "\"limits\":[{\"kind\":\"weekly_all\",\"percent\":1}]}")
        lookup ClaudeFiveHour (snapMetrics st) @?= Just (Absent (NotApplicable NaNoFiveHourLimit))
  , testCase "an entry of limits[] that is not an object: five-hour unknown, the entry counted" $ do
      st <- norm ultra "{\"five_hour\":null,\"limits\":[{\"kind\":\"weekly_all\",\"percent\":1},5]}"
      (lookup ClaudeFiveHour (snapMetrics st), snapIgnored st) @?= (Nothing, 1)
  , testCase "two scoped windows whose slugs collide: the later one gets _2, none is dropped" $ do
      st <- norm individual "{\"limits\":[{\"kind\":\"weekly_scoped\",\"scope_key\":\"x y\",\"percent\":1},{\"kind\":\"weekly_scoped\",\"scope_key\":\"x_y\",\"percent\":2},{\"kind\":\"weekly_scoped\",\"scope_key\":\"x-y\",\"percent\":3}],\"seven_day_sonnet\":{\"utilization\":9}}"
      [(m, pctOf v) | (m, v) <- snapMetrics st, m /= ClaudeSpend]
        @?= [(ClaudeOtherWeekly "x_y", 1), (ClaudeOtherWeekly "x_y_2", 2), (ClaudeOtherWeekly "x_y_3", 3), (ClaudeOtherWeekly "sonnet", 9)]
  , testCase "money needs its currency and exponent: missing or malformed makes the spend unknown" $
      forM_
        [ "{\"amount_minor\":4128,\"exponent\":2}"
        , "{\"amount_minor\":4128,\"currency\":\"US\",\"exponent\":2}"
        , "{\"amount_minor\":4128,\"currency\":\"U$D\",\"exponent\":2}"
        , "{\"amount_minor\":4128,\"currency\":7,\"exponent\":2}"
        , "{\"amount_minor\":4128,\"currency\":\"USD\"}"
        , "{\"amount_minor\":4128,\"currency\":\"USD\",\"exponent\":\"2\"}"
        ]
        $ \used -> do
          st <- norm individual ("{\"spend\":{\"enabled\":true,\"used\":" <> used <> "}}")
          lookup ClaudeSpend (snapMetrics st) @?= Just (Absent (Unknown UnknownNotReported))
  , testCase "a currency code in another case is that currency" $ do
      st <- norm individual "{\"spend\":{\"enabled\":true,\"used\":{\"amount_minor\":4128,\"currency\":\"usd\",\"exponent\":2},\"limit\":{\"amount_minor\":10000,\"currency\":\"Usd\",\"exponent\":2}}}"
      fmap spendOf (lookup ClaudeSpend (snapMetrics st)) @?= Just (Just (Money 41.28 usd, LimitEnforced (Money 100 usd) OriginLogin, ScopePersonal))
  , testCase "a limit that is unreadable or in another currency makes the spend unknown" $
      forM_
        [ "{\"amount_minor\":10000,\"currency\":\"EUR\",\"exponent\":2}"
        , "{\"amount_minor\":10000}"
        , "\"lots\""
        ]
        $ \lim -> do
          st <- norm individual ("{\"spend\":{\"enabled\":true,\"used\":{\"amount_minor\":4128,\"currency\":\"USD\",\"exponent\":2},\"limit\":" <> lim <> "}}")
          lookup ClaudeSpend (snapMetrics st) @?= Just (Absent (Unknown UnknownNotReported))
  , testCase "extra_usage without its currency or decimal places: unknown, never dollars" $
      forM_
        [ "{\"is_enabled\":true,\"used_credits\":1234,\"monthly_limit\":50000,\"decimal_places\":2}"
        , "{\"is_enabled\":true,\"used_credits\":1234,\"monthly_limit\":50000,\"currency\":\"USD\"}"
        , "{\"is_enabled\":true,\"used_credits\":1234,\"monthly_limit\":\"x\",\"currency\":\"USD\",\"decimal_places\":2}"
        ]
        $ \ex -> do
          st <- norm individual ("{\"extra_usage\":" <> ex <> "}")
          lookup ClaudeSpend (snapMetrics st) @?= Just (Absent (Unknown UnknownNotReported))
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
  , fakeMdatFails :: IORef Bool
  -- ^ the Keychain metadata read fails (not "no item")
  , fakeSecretFails :: IORef Bool
  -- ^ the Keychain secret read fails (not "no item")
  , fakeUnreadable :: IORef [FilePath]
  , fakeByPath :: IORef [(ByteString, Either HttpFailure Response)]
  -- ^ answers for other paths than the usage request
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
    <*> newIORef False
    <*> newIORef False
    <*> newIORef []
    <*> newIORef []

seams :: Fake -> Bool -> ClaudeSeams
seams f darwin =
  ClaudeSeams
    { seamProcesses = Processes {capture = cap, session = \_ _ _ -> pure (Left SpawnRefused)}
    , seamFiles = Files rd st
    , seamHttp = pure . Http $ \r -> do
        modifyIORef' (fakeRequests f) (<> [r])
        byPath <- readIORef (fakeByPath f)
        maybe (readIORef (fakeResponse f)) pure (lookup (requestPath r) byPath)
    , seamClock = pure at
    , seamDarwin = darwin
    , seamRemoveEnv = ["MY_ADMIN_KEY"]
    }
  where
    cap sp _ = do
      modifyIORef' (fakeCalls f) (<> [sp])
      case specProgram sp of
        "/usr/bin/security"
          | "-w" `elem` specArgs sp -> do
              failing <- readIORef (fakeSecretFails f)
              if failing
                then pure (Right (Captured (ExitFailure 51) "" "CANARY-STDERR"))
                else maybe (Right (Captured (ExitFailure 44) "" "")) (\c -> Right (Captured ExitSuccess c "")) <$> readIORef (fakeCredential f)
          | otherwise -> do
              failing <- readIORef (fakeMdatFails f)
              if failing
                then pure (Left TimedOut)
                else maybe (Right (Captured (ExitFailure 44) "" "")) (\m -> Right (Captured ExitSuccess ("keychain: \"/CANARY/login.keychain-db\"\n" <> m <> "\n    \"acct\"<blob>=\"CANARY-USER\"\n") "")) <$> readIORef (fakeMdat f)
        "claude" -> fmap (\b -> Captured ExitSuccess b "") <$> readIORef (fakeAuth f)
        _ -> pure (Left ProgramNotFound)
    rd p _ = do
      unreadable <- readIORef (fakeUnreadable f)
      if p `elem` unreadable then pure FileUnreadable else maybe FileMissing FileContent . lookup p <$> readIORef (fakeFiles f)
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
  job <- sessionJob (seams f darwin) env mode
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
  , testCase "account, organization and plan changes each miss" $
      forM_ [("accountUuid", "CANARY-ACCOUNT-2"), ("organizationUuid", "CANARY-ORG-2"), ("planDisplayName", "Max")] $ \(key, value) -> do
        f <- newFake
        _ <- runOnce f True (defaultEnv []) ModeSubscription at
        setIdentity f (replaceValue key value identityJson)
        (r, _, _) <- runOnce f True (defaultEnv []) ModeSubscription (addUTCTime 5 at)
        runCache r @?= Fresh
  , testCase "the mode, the organization type and the rate-limit tier are in the fingerprint" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeSubscription at
      (same, _, _) <- runOnce f True (defaultEnv []) ModeSubscription (addUTCTime 1 at)
      (mode', _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 2 at)
      runCache same @?= FromCache 1
      runCache mode' @?= Fresh
      forM_ [("organizationType", "claude_team"), ("organizationRateLimitTier", "default_claude_max_5x")] $ \(key, value) -> do
        g <- newFake
        _ <- runOnce g True (defaultEnv []) ModeSubscription at
        setIdentity g (replaceValue key value identityJson)
        (r, _, _) <- runOnce g True (defaultEnv []) ModeSubscription (addUTCTime 5 at)
        runCache r @?= Fresh
  , testCase "environments that differ in one override share no entry" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      (r, _, _) <- runOnce f True (defaultEnv [("ANTHROPIC_API_KEY", "x")]) ModeAuto (addUTCTime 5 at)
      runCache r @?= Fresh
  , testCase "a method change that leaves every input unchanged is seen after the TTL" $ do
      f <- newFake
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      (within, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 45 at)
      (after, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 46 at)
      (runCache within, runOutcome after) @?= (FromCache 45, Inapplicable NaNotSubscriptionLogin)
  -- step 1: the fingerprint, every run; absence is a value, unreadable state
  -- means "not cached", and neither is a verdict
  , testCase "no identity file: still a fingerprint, so an API-key login's verdict is cached" $ do
      f <- newFake
      modifyIORef' (fakeFiles f) (filter ((/= "/h/.claude.json") . fst))
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      (r1, _, _) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, calls2, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      (runOutcome r1, runOutcome r2, runCache r2, programs calls2)
        @?= (Inapplicable NaNotSubscriptionLogin, Inapplicable NaNotSubscriptionLogin, FromCache 1, ["/usr/bin/security find-generic-password -s Claude Code-credentials"])
  , testCase "no oauthAccount: still a fingerprint (the API-key-only user: windows not applicable, cached)" $ do
      f <- newFake
      setIdentity f "{\"numStartups\":3}"
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      writeIORef (fakeMdat f) Nothing
      (r1, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      (runOutcome r1, reqs, runCache r2) @?= (Inapplicable NaNotSubscriptionLogin, [], FromCache 1)
  , testCase "no Keychain item: still a fingerprint, the value is the absence" $ do
      f <- newFake
      writeIORef (fakeMdat f) Nothing
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      _ <- runOnce f True (defaultEnv []) ModeAuto at
      (r, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      runCache r @?= FromCache 1
  , testCase "an identity file that does not parse: not cached; on a claude.ai login identity_unknown, no request" $
      forM_ ["not json", "{\"oauthAccount\":5}", "[1,2]"] $ \bytes -> do
        f <- newFake
        setIdentity f bytes
        (r1, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
        (r2, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
        (runOutcome r1, reqs, runCache r2) @?= (Failed FailUnavailable ReasonIdentityUnknown, [], Fresh)
        readIORef (fakeEntries f) >>= (@?= []) . map fst
  , testCase "an unreadable identity file: not cached; an API-key login is still not applicable" $ do
      f <- newFake
      writeIORef (fakeUnreadable f) ["/h/.claude.json"]
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      (r1, _, _) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      (runOutcome r1, runCache r2) @?= (Inapplicable NaNotSubscriptionLogin, Fresh)
  , testCase "a failing Keychain metadata read: not cached, and not a verdict" $ do
      f <- newFake
      writeIORef (fakeMdatFails f) True
      (r1, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, _, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      assertBool (show (runOutcome r1)) (answeredRun r1)
      (length reqs, runCache r2) @?= (1, Fresh)
      readIORef (fakeEntries f) >>= (@?= []) . map fst
  , testCase "on Linux, no credentials file: still a fingerprint" $ do
      f <- newFake
      writeIORef (fakeStamps f) []
      modifyIORef' (fakeFiles f) (filter ((/= "/h/.claude/.credentials.json") . fst))
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      _ <- runOnce f False (defaultEnv []) ModeAuto at
      (r, _, _) <- runOnce f False (defaultEnv []) ModeAuto (addUTCTime 1 at)
      runCache r @?= FromCache 1
  -- step 2: claude auth status on a miss
  , testCase "claude not installed is unavailable" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Left ProgramNotFound)
      (r, _, _) <- runOnce f True (defaultEnv []) ModeAuto at
      runOutcome r @?= Failed FailUnavailable ReasonNotInstalled
  , testCase "not logged in is auth_error" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":false,\"authMethod\":\"none\"}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonNotLoggedIn, [])
  , testCase "the logged-out macOS user (identity kept, Keychain item gone) is auth_error" $ do
      f <- newFake
      writeIORef (fakeMdat f) Nothing
      writeIORef (fakeCredential f) Nothing
      writeIORef (fakeAuth f) (Right "{\"loggedIn\":false}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonNotLoggedIn, [])
  , testCase "another login method is not applicable, and that verdict is cached" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Right apiKeyLogin)
      (r1, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (r2, calls2, _) <- runOnce f True (defaultEnv []) ModeAuto (addUTCTime 1 at)
      (runOutcome r1, reqs, runOutcome r2, runCache r2, length calls2) @?= (Inapplicable NaNotSubscriptionLogin, [], Inapplicable NaNotSubscriptionLogin, FromCache 1, 1)
  -- step 3: a claude.ai login; the local identity must be established
  , testCase "a claude.ai login without oauthAccount: identity_unknown, no request" $ do
      f <- newFake
      setIdentity f "{\"numStartups\":3}"
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "oauthAccount without an account or an organization id: identity_unknown, no request" $
      forM_ ["accountUuid", "organizationUuid"] $ \key -> do
        f <- newFake
        setIdentity f (replaceValue key "" identityJson)
        (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
        (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "auth status naming another organization, or none: identity_unknown, no request" $
      forM_
        [ "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"OTHER\",\"email\":\"canary.alice@example.com\",\"subscriptionType\":\"max\"}"
        , "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"email\":\"canary.alice@example.com\",\"subscriptionType\":\"max\"}"
        ]
        $ \auth -> do
          f <- newFake
          writeIORef (fakeAuth f) (Right auth)
          (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
          (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "another email, or an email missing on either side: identity_unknown, no request" $ do
      let other = "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"CANARY-ORG-1\",\"email\":\"bob@example.com\",\"subscriptionType\":\"max\"}"
          missing = "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"CANARY-ORG-1\",\"subscriptionType\":\"max\"}"
      forM_ [(other, identityJson), (missing, identityJson), (authJson, replaceValue "emailAddress" "" identityJson)] $ \(auth, ident) -> do
        f <- newFake
        writeIORef (fakeAuth f) (Right auth)
        setIdentity f ident
        (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
        (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  , testCase "no credential while auth status says logged in: credential_unavailable, no request" $ do
      f <- newFake
      writeIORef (fakeCredential f) Nothing
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonCredentialUnavailable, [])
  , testCase "an unreadable or unparseable credential: credential_unavailable, no request" $ do
      f <- newFake
      writeIORef (fakeSecretFails f) True
      (r1, _, reqs1) <- runOnce f True (defaultEnv []) ModeAuto at
      g <- newFake
      writeIORef (fakeCredential g) (Just "not json")
      (r2, _, reqs2) <- runOnce g True (defaultEnv []) ModeAuto at
      (runOutcome r1, reqs1, runOutcome r2, reqs2)
        @?= (Failed FailUnavailable ReasonCredentialUnavailable, [], Failed FailUnavailable ReasonCredentialUnavailable, [])
  , testCase "an expired credential: credential_expired, no request" $ do
      f <- newFake
      writeIORef (fakeCredential f) (Just "{\"claudeAiOauth\":{\"accessToken\":\"t\",\"expiresAt\":1000,\"subscriptionType\":\"max\",\"rateLimitTier\":\"default_claude_max_20x\"}}")
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
      (runOutcome r, reqs) @?= (Failed FailAuth ReasonCredentialExpired, [])
  , testCase "a subscription type that differs, or is missing on either side: identity_unknown, no request" $ do
      let noSub = "{\"loggedIn\":true,\"authMethod\":\"claude.ai\",\"orgId\":\"CANARY-ORG-1\",\"email\":\"canary.alice@example.com\"}"
      forM_
        [ (authJson, Just "{\"claudeAiOauth\":{\"accessToken\":\"t\",\"subscriptionType\":\"pro\",\"rateLimitTier\":\"default_claude_max_20x\"}}")
        , (authJson, Just "{\"claudeAiOauth\":{\"accessToken\":\"t\",\"rateLimitTier\":\"default_claude_max_20x\"}}")
        , (noSub, Just credentialJson)
        ]
        $ \(auth, cred) -> do
          f <- newFake
          writeIORef (fakeAuth f) (Right auth)
          writeIORef (fakeCredential f) cred
          (r, _, reqs) <- runOnce f True (defaultEnv []) ModeAuto at
          (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonIdentityUnknown, [])
  -- mode "subscription": no auth status
  , testCase "mode subscription starts no auth status and needs no claude" $ do
      f <- newFake
      writeIORef (fakeAuth f) (Left ProgramNotFound)
      (r, calls, _) <- runOnce f True (defaultEnv []) ModeSubscription at
      assertBool (show (runOutcome r)) (answeredRun r)
      assertBool "no claude" ("claude auth status --json" `notElem` programs calls)
  , testCase "mode subscription without oauthAccount, or without a credential: auth_error, no request" $ do
      f <- newFake
      setIdentity f "{}"
      (r1, _, reqs1) <- runOnce f True (defaultEnv []) ModeSubscription at
      g <- newFake
      writeIORef (fakeCredential g) Nothing
      (r2, _, reqs2) <- runOnce g True (defaultEnv []) ModeSubscription at
      (runOutcome r1, reqs1, runOutcome r2, reqs2) @?= (Failed FailAuth ReasonNotLoggedIn, [], Failed FailAuth ReasonNotLoggedIn, [])
  , testCase "mode subscription with an unreadable credential: credential_unavailable" $ do
      f <- newFake
      writeIORef (fakeSecretFails f) True
      (r, _, reqs) <- runOnce f True (defaultEnv []) ModeSubscription at
      (runOutcome r, reqs) @?= (Failed FailUnavailable ReasonCredentialUnavailable, [])
  -- a directory variable that is set but empty: never the default item
  , testCase "a set but empty directory variable: credential_unavailable, no Keychain read, not cached" $
      forM_ ["CLAUDE_SECURESTORAGE_CONFIG_DIR", "CLAUDE_CONFIG_DIR"] $ \var -> do
        f <- newFake
        (r1, calls, reqs) <- runOnce f True (defaultEnv [(var, "")]) ModeAuto at
        (r2, _, _) <- runOnce f True (defaultEnv [(var, "")]) ModeAuto (addUTCTime 1 at)
        (runOutcome r1, reqs, runCache r2) @?= (Failed FailUnavailable ReasonCredentialUnavailable, [], Fresh)
        [c | c <- programs calls, "security" `isInfixOf` c] @?= []
  , testCase "a shown request or capture carries no token" $ do
      let shown = show (usageRequest "CANARY-TOKEN") <> show (Captured ExitSuccess "{\"accessToken\":\"CANARY-TOKEN\"}" "CANARY-ERR")
      assertBool shown (not ("CANARY" `isInfixOf` shown))
      assertBool shown ("authorization" `isInfixOf` shown && "stdout 30 bytes" `isInfixOf` shown)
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
    setIdentity f bytes = modifyIORef' (fakeFiles f) (\fs -> ("/h/.claude.json", bytes) : filter ((/= "/h/.claude.json") . fst) fs)
    apiKeyLogin = "{\"loggedIn\":true,\"authMethod\":\"api_key\"}"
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

-- | The program with the fake usage answers for the session, and another
-- HTTP seam (the real one, against loopback) for every other path.
runProgramWithAdmin :: Fake -> IO Http -> BS.ByteString -> [(String, String)] -> [String] -> IO (Int, BS.ByteString, BS.ByteString)
runProgramWithAdmin f adminHttp = runProgramWith f $ do
  real <- adminHttp
  fake <- seamHttp (seams f True)
  pure (Http (\r -> if requestPath r == "/api/oauth/usage" then httpGet fake r else httpGet real r))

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

-- | Claude only, Enterprise billing for the synthetic user, key in
-- SOME_ADMIN_KEY.
enterpriseConfig :: BS.ByteString
enterpriseConfig =
  claudeOnly
    <> "[providers.claude]\nmode = \"enterprise\"\n[providers.claude.billing]\nadmin_key_env = \"SOME_ADMIN_KEY\"\nuser_id = \"user_01SYNTHETICCANARY000001\"\n"

-- | Claude only, mode auto, admin billing configured: an sk-ant-api01- key
-- makes it Enterprise.
autoBillingConfig :: BS.ByteString
autoBillingConfig =
  claudeOnly <> "[providers.claude.billing]\nadmin_key_env = \"SOME_ADMIN_KEY\"\nuser_id = \"user_01SYNTHETICCANARY000001\"\n"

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
  , testCase "the configured admin key variable is removed from every Claude child" $ do
      f <- newFake
      let cfg = claudeOnly <> "[providers.claude.billing]\nadmin_key_env = \"SOME_ADMIN_KEY\"\n"
      _ <- runProgram f cfg [] ["--no-cache"]
      calls <- readIORef (fakeCalls f)
      assertBool "Claude started programs (control)" (length calls >= 2)
      assertBool (show (map specRemoveEnv calls)) (all (("SOME_ADMIN_KEY" `elem`) . specRemoveEnv) calls)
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
  , testCase "enterprise spend through the whole program: every format, and no canary leaves" $ do
      f <- newFake
      limits <- BS.readFile "test/fixtures/claude/spend_limits_monthly.json"
      writeIORef (fakeByPath f) [("/v1/organizations/spend_limits/effective", Right (Response 200 limits))]
      let envs = [("SOME_ADMIN_KEY", "sk-ant-api01-CANARY-ADMIN-KEY")]
      runs <- mapM (runProgram f enterpriseConfig envs . (<> ["--debug"])) [[], ["--json"], ["--compact"], ["--statusline"]]
      mapM_ (\(code, _, _) -> code @?= 0) runs
      let (_, status, _) = runs !! 3
      status @?= "claude 5h:n/a wk:54% fable:12% spend:$314.02/$500.00\n"
      reqs <- readIORef (fakeRequests f)
      let admin = [r | r <- reqs, requestPath r == "/v1/organizations/spend_limits/effective"]
      assertBool "the spend limits were asked (control)" (not (null admin))
      assertBool "with the key and the user filter" (all (\r -> lookup "x-api-key" (requestHeaders r) == Just "sk-ant-api01-CANARY-ADMIN-KEY" && lookup "user_ids[]" (requestQuery r) == Just "user_01SYNTHETICCANARY000001") admin)
      entries <- readIORef (fakeEntries f)
      assertBool "the admin answer was cached" (isJust (lookup SourceClaudeEnterprise entries))
      let canaries = ["CANARY", "canary", "user_01SYNTHETIC", "sk-ant", "spl_01"]
      -- every canary was in what the sources received
      [c | c <- canaries, c `BS.isInfixOf` (limits <> "sk-ant-api01-CANARY-ADMIN-KEY")] @?= canaries
      [c | c <- canaries, any (c `BS.isInfixOf`) (concat [[o, e] | (_, o, e) <- runs] <> map (encodeEntry . snd) entries)] @?= []
  , testCase "console spend through the whole program: delayed data against the informational budget" $ do
      f <- newFake
      cost <- BS.readFile "test/fixtures/claude/analytics_cost_month.json"
      writeIORef (fakeByPath f) [("/v1/organizations/analytics/cost", Right (Response 200 cost))]
      let cfg = claudeOnly <> "[providers.claude]\nmode = \"console\"\n[providers.claude.billing]\nadmin_key_env = \"SOME_ADMIN_KEY\"\nuser_id = \"user_01SYNTHETICCANARY000001\"\nmonthly_budget_usd = \"500.00\"\n"
      (code, status, _) <- runProgram f cfg [("SOME_ADMIN_KEY", "sk-ant-admin01-CANARY")] ["--statusline"]
      (_, json, _) <- runProgram f cfg [("SOME_ADMIN_KEY", "sk-ant-admin01-CANARY")] ["--json", "--no-cache"]
      (code, status) @?= (0, "claude 5h:n/a wk:54% fable:12% spend:$412.80/~$500.00\n")
      assertBool (BC.unpack json) (all (`BS.isInfixOf` json) ["\"source\": \"console_cost_analytics\"", "\"freshness\": \"delayed\"", "\"data_as_of\": \"2026-12-17T10:00:00Z\"", "\"selected_by\": \"configured_user_id\""])
      reqs <- readIORef (fakeRequests f)
      [lookup "starting_at" (requestQuery r) | r <- reqs, requestPath r == "/v1/organizations/analytics/cost"] @?= [Just "2026-12-01T00:00:00Z", Just "2026-12-01T00:00:00Z"]
      entries <- readIORef (fakeEntries f)
      (_, human, herr) <- runProgram f cfg [("SOME_ADMIN_KEY", "sk-ant-admin01-CANARY")] ["--debug"]
      let canaries = ["CANARY", "canary", "user_01SYNTHETIC", "sk-ant"]
      [c | c <- canaries, c `BS.isInfixOf` (cost <> "sk-ant-admin01-CANARY")] @?= canaries
      [c | c <- canaries, any (c `BS.isInfixOf`) ([status, json, human, herr] <> map (encodeEntry . snd) entries)] @?= []
  , testCase "the two Claude sources are independent: a failing admin source leaves the windows, and the reverse" $ do
      f <- newFake
      writeIORef (fakeByPath f) [("/v1/organizations/spend_limits/effective", Right (Response 503 ""))]
      (_, status1, _) <- runProgram f enterpriseConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline", "--no-cache"]
      g <- newFake
      limits <- BS.readFile "test/fixtures/claude/spend_limits_monthly.json"
      writeIORef (fakeByPath g) [("/v1/organizations/spend_limits/effective", Right (Response 200 limits))]
      writeIORef (fakeResponse g) (Right (Response 503 ""))
      (_, status2, _) <- runProgram g enterpriseConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline", "--no-cache"]
      (status1, status2) @?= ("claude 5h:n/a wk:54% fable:12% spend:-\n", "claude 5h:- wk:- fable:- spend:$314.02/$500.00\n")
  , testCase "real HTTP failures of an admin request expose neither the key nor the user id" $ do
      let echo status req = respond status ("{\"error\":{\"message\":\"CANARY " <> req <> "\"}}") req
      refused <- bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        fromIntegral <$> socketPort sock
      forM_ [Just (echo 401), Just (echo 400), Just (echo 503), Nothing] $ \handler -> do
        let withServer act = case handler of
              Just h -> withRecordingServer h (\port _ reqs -> act port (Just reqs))
              Nothing -> act refused Nothing
        withServer $ \port reqs -> do
          f <- newFake
          -- the session source answers from the fake; only the admin request goes to loopback
          let http = newHttpFor defaultHttpLimits (loopback port) Nothing
              key = "sk-ant-api01-CANARY-ADMIN-KEY"
          runs <- mapM (\a -> runProgramWithAdmin f http enterpriseConfig [("SOME_ADMIN_KEY", key)] (a <> ["--debug", "--no-cache"])) [[], ["--json"], ["--compact"], ["--statusline"]]
          case reqs of
            Just r -> readIORef r >>= \rs -> assertBool "the key and the user id reached the server (control)" (any (\q -> BC.pack key `BS.isInfixOf` q && "user_01SYNTHETICCANARY000001" `BS.isInfixOf` q) rs)
            Nothing -> pure ()
          [c | c <- ["CANARY", "user_01SYNTHETIC", "sk-ant"], any (c `BS.isInfixOf`) (concat [[o, e] | (_, o, e) <- runs])] @?= []
  , testCase "a session entry stored while admin billing served spend answers a run without billing truly" $ do
      f <- newFake
      limits <- BS.readFile "test/fixtures/claude/spend_limits_monthly.json"
      writeIORef (fakeByPath f) [("/v1/organizations/spend_limits/effective", Right (Response 200 limits))]
      (_, withBilling, _) <- runProgram f autoBillingConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline"]
      (_, without, _) <- runProgram f claudeOnly [] ["--statusline"]
      (_, again, _) <- runProgram f claudeOnly [] ["--statusline"]
      usageRequests <- length . filter ((== "/api/oauth/usage") . requestPath) <$> readIORef (fakeRequests f)
      -- the session entry of the first run serves both later runs (one usage request in all)
      (withBilling, without, again, usageRequests)
        @?= ( "claude 5h:n/a wk:54% fable:12% spend:$314.02/$500.00\n"
            , "claude 5h:n/a wk:54% fable:12% spend:n/a\n"
            , "claude 5h:n/a wk:54% fable:12% spend:n/a\n"
            , 1
            )
  , testCase "a session entry stored without admin billing answers a run with billing: spend from the admin source" $ do
      f <- newFake
      limits <- BS.readFile "test/fixtures/claude/spend_limits_monthly.json"
      writeIORef (fakeByPath f) [("/v1/organizations/spend_limits/effective", Right (Response 200 limits))]
      (_, without, _) <- runProgram f claudeOnly [] ["--statusline"]
      (_, withBilling, _) <- runProgram f autoBillingConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline"]
      usageRequests <- length . filter ((== "/api/oauth/usage") . requestPath) <$> readIORef (fakeRequests f)
      (without, withBilling, usageRequests)
        @?= ("claude 5h:n/a wk:54% fable:12% spend:n/a\n", "claude 5h:n/a wk:54% fable:12% spend:$314.02/$500.00\n", 1)
  , testCase "a 429 from admin billing: no second request within the billing period" $ do
      f <- newFake
      writeIORef (fakeByPath f) [("/v1/organizations/spend_limits/effective", Right (Response 429 ""))]
      _ <- runProgram f enterpriseConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline"]
      _ <- runProgram f enterpriseConfig [("SOME_ADMIN_KEY", "sk-ant-api01-x")] ["--statusline"]
      reqs <- readIORef (fakeRequests f)
      length [r | r <- reqs, requestPath r == "/v1/organizations/spend_limits/effective"] @?= 1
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


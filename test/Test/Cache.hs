{-# OPTIONS_GHC -Wno-orphans #-}

-- | The cache: decisions, codec and files.
module Test.Cache
  ( tests
  , genSnapshot
  ) where

import Control.Monad (forM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Bits ((.&.))
import Data.List (isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Ratio ((%))
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.Directory (createDirectory, createDirectoryLink, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, arbitrary, choose, elements, forAll, listOf, oneof, resize, testProperty, vectorOf, (===))

import Nokori.Cache
import Nokori.Model
import Nokori.Money (Money (..), parseCurrency, usd)
import Test.Support

tests :: TestTree
tests =
  testGroup
    "cache"
    [ testGroup "decision" decisionTests
    , testGroup "codec" codecTests
    , testGroup "files" fileTests
    , testCase "directory from the environment" $ do
        cacheDirectory (Just "/x") (Just "/h") @?= Just "/x/nokori-meter"
        cacheDirectory (Just "rel") (Just "/h") @?= Just "/h/.cache/nokori-meter"
        cacheDirectory Nothing Nothing @?= Nothing
    ]

entry :: UTCTime -> EntryContent -> Entry
entry t = Entry SourceCodexAppServer "fp1" t

decisionTests :: [TestTree]
decisionTests =
  [ testCase "same source and fingerprint within the TTL is a hit" $
      decide (addUTCTime 10 at) 45 SourceCodexAppServer "fp1" (Just (entry at StoredRateLimited))
        @?= Hit (Failed FailUnavailable ReasonRateLimited) 10
  , testCase "exactly at the TTL is a hit" $
      decide (addUTCTime 45 at) 45 SourceCodexAppServer "fp1" (Just (entry at (StoredInapplicable NaNotSubscriptionLogin)))
        @?= Hit (Inapplicable NaNotSubscriptionLogin) 45
  , testCase "past the TTL is a miss" $
      decide (addUTCTime 45.001 at) 45 SourceCodexAppServer "fp1" (Just (entry at StoredRateLimited)) @?= Miss
  , testCase "another fingerprint is a miss" $
      decide at 45 SourceCodexAppServer "fp2" (Just (entry at StoredRateLimited)) @?= Miss
  , testCase "another source is a miss" $
      decide at 45 SourceCopilotUser "fp1" (Just (entry at StoredRateLimited)) @?= Miss
  , testCase "an entry dated in the future is a miss" $
      decide at 45 SourceCodexAppServer "fp1" (Just (entry (addUTCTime 1 at) StoredRateLimited)) @?= Miss
  , testCase "no entry is a miss" $ decide at 45 SourceCodexAppServer "fp1" Nothing @?= Miss
  ]

-- ---------------------------------------------------------------------------
-- Generators

genRational :: Gen Rational
genRational = do
  n <- oneof [choose (-1000000, 1000000), arbitrary]
  d <- oneof [elements [1, 2, 3, 100, 1000000], choose (1, 10 ^ (30 :: Int))]
  pure (n % d)

genTime :: Gen UTCTime
genTime = do
  s <- choose (0, 253402300799 :: Integer)
  ps <- choose (0, 999999999999 :: Integer)
  pure (posixSecondsToUTCTime (fromInteger s + fromRational (ps % 1000000000000)))

genText :: Gen T.Text
genText = T.pack <$> resize 20 arbitrary

genReason :: Gen Reason
genReason =
  oneof
    [ elements
        [ ReasonNotInstalled, ReasonStartFailed, ReasonNotLoggedIn, ReasonAuthRejected, ReasonCredentialExpired, ReasonCredentialUnavailable
        , ReasonIdentityUnknown, ReasonTimeout, ReasonProtocolError, ReasonRpcError
        , ReasonRateLimited, ReasonNetworkError, ReasonTlsTrustUnavailable, ReasonResponseTooLarge, ReasonAttributionMismatch
        , ReasonBillingUserIdMissing, ReasonBillingKeyNotConfigured, ReasonBillingKindUndecidable, ReasonSpendLimitsNotSupported, ReasonAdminKeyRejected, ReasonNoSource, ReasonInternal
        ]
    , ReasonExitStatus <$> arbitrary
    , ReasonHttpStatus <$> arbitrary
    , ReasonServerError <$> arbitrary
    , ReasonBillingKeyUnset <$> genText
    ]

genReached :: Gen ReachedType
genReached = elements [ReachedRateLimit, ReachedOwnerCreditsDepleted, ReachedMemberCreditsDepleted, ReachedOwnerUsageLimit, ReachedMemberUsageLimit, ReachedUnrecognized]

genAbsence :: Gen Absence
genAbsence =
  oneof
    [ NotApplicable <$> elements [NaNoFiveHourLimit, NaNotSubscriptionLogin, NaUsageCreditsDisabled, NaNoCopilotAccess]
    , Unknown <$> oneof [elements [UnknownNotReported, UnknownNoDataForPeriod, UnknownUnsupportedCurrency], UnknownLimitReached <$> genReached]
    , Unavailable <$> genReason
    ]

genMoney :: Gen Money
genMoney = Money <$> genRational <*> elements (usd : [c | Just c <- [parseCurrency "EUR"]])

genSpend :: Gen Spend
genSpend =
  Spend
    <$> genMoney
    <*> elements [SourceMemberSession, SourceEnterpriseSpendLimits, SourceConsoleCostAnalytics]
    <*> elements [SelectedByActiveLogin, SelectedByConfiguredUserId]
    <*> elements [ScopePersonal, ScopeUnverified]
    <*> oneof [pure Nothing, Just <$> (Period CalendarMonthUtc <$> genTime <*> genTime)]
    <*> oneof
      [ LimitEnforced <$> genMoney <*> elements [OriginLogin, OriginUser, OriginSeatTier, OriginGroup, OriginOrganization, OriginUnrecognized]
      , elements [LimitUnlimited, LimitNotApplicable, LimitUnknown]
      , LimitUnavailable <$> genReason
      ]
    <*> genTime
    <*> elements [FreshnessLive, FreshnessDelayed]
    <*> elements [[], [NoteZeroMayBeUnavailable], [NoteLimitAutoRaised], [NoteZeroMayBeUnavailable, NoteLimitAutoRaised]]

genState :: Gen MetricState
genState =
  oneof
    [ Absent <$> genAbsence
    , (\n u r m -> Reported (ValueWindow (Window n (mkPercent u) r m))) <$> genText <*> genRational <*> maybeOf genTime <*> maybeOf arbitrary
    , (\n un a r -> Reported (ValueQuota (Quota n un a r)))
        <$> genText
        <*> genText
        <*> oneof [pure QuotaUnlimited, QuotaLimited <$> maybeOf genRational <*> maybeOf genRational <*> maybeOf genRational <*> (mkPercent <$> genRational)]
        <*> maybeOf genTime
    , Reported . ValueSpend <$> genSpend
    ]
  where
    maybeOf g = oneof [pure Nothing, Just <$> g]

genMetricId :: Gen MetricId
genMetricId =
  oneof
    [ elements [CodexFiveHour, CodexWeekly, CopilotPremium, ClaudeFiveHour, ClaudeWeekly, ClaudeFableWeekly, ClaudeSpend]
    , CopilotOther <$> genText
    , ClaudeOtherWeekly <$> genText
    ]

genSnapshot :: Gen Snapshot
genSnapshot =
  Snapshot
    <$> genTime
    <*> (choose (0, 6) >>= \n -> vectorOf n ((,) <$> genMetricId <*> genState))
    <*> oneof [pure Nothing, Just <$> genText]
    <*> listOf (oneof [NoteLimitReached <$> genReached, NoteCredits <$> oneof [elements [CreditsUnlimited, CreditsNone, CreditsUnrecognized], CreditsBalance <$> genRational]])
    <*> choose (0, 50)

genEntry :: Gen Entry
genEntry =
  Entry
    <$> elements [SourceCodexAppServer, SourceCopilotUser, SourceClaudeSession, SourceClaudeEnterprise, SourceClaudeConsole, SourceClaudeAdmin]
    <*> genText
    <*> genTime
    <*> oneof
      [ StoredAnswer <$> genSnapshot
      , StoredInapplicable <$> elements [NaNoFiveHourLimit, NaNotSubscriptionLogin, NaUsageCreditsDisabled, NaNoCopilotAccess]
      , pure StoredRateLimited
      ]

-- ---------------------------------------------------------------------------
-- Codec

codecTests :: [TestTree]
codecTests =
  [ testProperty "an entry reads back equal" $ forAll genEntry $ \e -> decodeEntry (encodeEntry e) === Just e
  , testCase "money stays exact" $ do
      let e = entry at (StoredAnswer (snapshot [(ClaudeSpend, Reported (ValueSpend (consoleSpend (41280000001 % 1000000000))))]))
      decodeEntry (encodeEntry e) @?= Just e
  , testCase "corrupt bytes are Nothing" $ mapM_ (\b -> decodeEntry b @?= Nothing) ["", "{", "null", "[]", BS.pack [0xff, 0xfe]]
  , testCase "a foreign format is Nothing" $ do
      let bytes = encodeEntry (entry at StoredRateLimited)
      decodeEntry (replaceOnce "\"format\": 1" "\"format\": 2" bytes) @?= Nothing
  , testCase "an unknown source is Nothing" $
      decodeEntry (replaceOnce "codex_app_server" "someone_else" (encodeEntry (entry at StoredRateLimited))) @?= Nothing
  , testCase "a ratio with a zero denominator is Nothing" $ do
      let e = entry at (StoredAnswer (snapshot [(CodexWeekly, window "weekly" 50 Nothing Nothing)]))
      decodeEntry (replaceOnce "\"50/1\"" "\"50/0\"" (encodeEntry e)) @?= Nothing
  , testCase "a ratio with 81 digits is Nothing" $ do
      let e = entry at (StoredAnswer (snapshot [(CodexWeekly, window "weekly" 50 Nothing Nothing)]))
      decodeEntry (replaceOnce "\"50/1\"" ("\"" <> BC.replicate 81 '1' <> "/1\"") (encodeEntry e)) @?= Nothing
  ]
  where
    replaceOnce old new bytes = let (a, b) = BS.breakSubstring old bytes in if BS.null b then bytes else a <> new <> BS.drop (BS.length old) b

-- ---------------------------------------------------------------------------
-- Files

mode :: FilePath -> IO Int
mode p = fromIntegral . (.&. 0o777) . fileMode <$> getFileStatus p

fileTests :: [TestTree]
fileTests =
  [ testCase "a first write creates the directory 0700 and the file 0600" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
          c = realCacheFiles dir
      saveEntry c (entry at StoredRateLimited)
      (,) <$> mode dir <*> mode (dir </> "codex_app_server.json") >>= (@?= (0o700, 0o600))
      loadEntry c SourceCodexAppServer >>= (@?= Just (entry at StoredRateLimited))
  , testCase "missing parent directories are created" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "not" </> "yet" </> "nokori-meter"
      saveEntry (realCacheFiles dir) (entry at StoredRateLimited)
      mode dir >>= (@?= 0o700)
  , testCase "an entry in a directory others can write is not used" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
          files = realCacheFiles dir
      saveEntry files (entry at StoredRateLimited)
      fresh <- loadEntry files (entrySource (entry at StoredRateLimited))
      assertBool "control: a hit at 0700" (isJust fresh)
      results <- mapM (\m -> setFileMode dir m >> loadEntry files (entrySource (entry at StoredRateLimited))) [0o777, 0o720, 0o702]
      map isJust results @?= [False, False, False]
  , testCase "an entry file others can write is not used" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
          files = realCacheFiles dir
          src = entrySource (entry at StoredRateLimited)
      saveEntry files (entry at StoredRateLimited)
      names <- filter (not . ("." `isPrefixOf`)) <$> listDirectory dir
      results <- mapM (\m -> mapM_ (\n -> setFileMode (dir </> n) m) names >> loadEntry files src) [0o666, 0o620, 0o602, 0o644]
      map isJust results @?= [False, False, False, True]
  , testCase "a read creates nothing" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
      loadEntry (realCacheFiles dir) SourceCodexAppServer >>= (@?= Nothing)
      doesDirectoryExist dir >>= (@?= False)
  , testCase "a loose directory is narrowed and a loose file replaced by a 0600 file" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
          file = dir </> "codex_app_server.json"
      createDirectory dir
      setFileMode dir 0o755
      BS.writeFile file "old"
      setFileMode file 0o644
      saveEntry (realCacheFiles dir) (entry at StoredRateLimited)
      (,) <$> mode dir <*> mode file >>= (@?= (0o700, 0o600))
  , testCase "no temporary file is left behind" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
          c = realCacheFiles dir
      forM_ [1 .. 3 :: Int] $ \_ -> saveEntry c (entry at StoredRateLimited)
      listDirectory dir >>= (@?= ["codex_app_server.json"])
  , testCase "a corrupt file is a miss" $ withSystemTempDirectory "cache" $ \tmp -> do
      let dir = tmp </> "nokori-meter"
      createDirectory dir
      BS.writeFile (dir </> "codex_app_server.json") "{\"format\": 1, \"source\": "
      loadEntry (realCacheFiles dir) SourceCodexAppServer >>= (@?= Nothing)
  , testCase "a directory that is a symbolic link is not used" $ withSystemTempDirectory "cache" $ \tmp -> do
      let real = tmp </> "elsewhere"
          dir = tmp </> "nokori-meter"
      createDirectory real
      createDirectoryLink real dir
      let c = realCacheFiles dir
      saveEntry c (entry at StoredRateLimited)
      listDirectory real >>= (@?= [])
      r <- loadEntry c SourceCodexAppServer
      assertBool "not loaded through the link" (isNothing r)
  , testCase "entries of different sources live side by side" $ withSystemTempDirectory "cache" $ \tmp -> do
      let c = realCacheFiles (tmp </> "nokori-meter")
          e2 = (entry at StoredRateLimited) {entrySource = SourceCopilotUser}
      saveEntry c (entry at StoredRateLimited)
      saveEntry c e2
      a <- loadEntry c SourceCodexAppServer
      b <- loadEntry c SourceCopilotUser
      assertBool "both" (isJust a && b == Just e2)
  ]

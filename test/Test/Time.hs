module Test.Time (tests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import Data.Time (addUTCTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Nokori.Model (Period (..), PeriodKind (..))
import Nokori.Time
import Test.Support

tests :: TestTree
tests =
  testGroup
    "time"
    [ testCase "relative deltas equal the previous implementation's" $ do
        golden <- BL.readFile "test/golden/baseline-renderings.json"
        cases <- either assertFailure pure (A.eitherDecode golden >>= A.parseEither deltas)
        let now = utc 2026 9 2 12 0 0
        [(s, humanizeDelta now (addUTCTime (fromInteger s) now)) | (s, _) <- cases] @?= cases
    , testGroup
        "calendar month (UTC)"
        [ testCase "an instant inside a month" $
            calendarMonthUtc (utc 2026 12 17 12 0 0)
              @?= Period CalendarMonthUtc (utc 2026 12 1 0 0 0) (utc 2027 1 1 0 0 0)
        , testCase "the first instant of a month belongs to it" $
            periodStart (calendarMonthUtc (utc 2026 11 1 0 0 0)) @?= utc 2026 11 1 0 0 0
        , testCase "the last instant of a month belongs to it" $
            calendarMonthUtc (addUTCTime (-0.000001) (utc 2026 12 1 0 0 0))
              @?= Period CalendarMonthUtc (utc 2026 11 1 0 0 0) (utc 2026 12 1 0 0 0)
        , testCase "leap February" $
            calendarMonthUtc (utc 2028 2 29 23 59 59)
              @?= Period CalendarMonthUtc (utc 2028 2 1 0 0 0) (utc 2028 3 1 0 0 0)
        , testCase "non-leap February" $
            periodEnd (calendarMonthUtc (utc 2027 2 28 23 59 59)) @?= utc 2027 3 1 0 0 0
        , testCase "year change" $
            calendarMonthUtc (utc 2026 12 31 23 59 59)
              @?= Period CalendarMonthUtc (utc 2026 12 1 0 0 0) (utc 2027 1 1 0 0 0)
        ]
    , testGroup
        "local clock"
        [ testCase "summer time in Copenhagen" $ formatClock copenhagen (utc 2026 9 2 16 20 0) @?= "18:20"
        , testCase "after the change to standard time" $ formatClock copenhagen (utc 2026 10 26 9 30 0) @?= "10:30"
        , testCase "UTC" $ formatClock utcZone (utc 2026 10 26 9 30 0) @?= "09:30"
        ]
    , testGroup
        "ages"
        [ testCase "seconds" $ humanizeAgo 45 @?= "45s ago"
        , testCase "minutes" $ humanizeAgo 750 @?= "12m ago"
        , testCase "hours" $ humanizeAgo 7800 @?= "2h 10m ago"
        , testCase "days" $ humanizeAgo (3 * 86400 + 4 * 3600) @?= "3d 4h ago"
        , testCase "clock skew counts as zero" $ humanizeAgo (-30) @?= "0s ago"
        ]
    , testGroup
        "instants"
        [ testCase "Z" $ parseInstant "2026-09-02T18:20:00Z" @?= Just (utc 2026 9 2 18 20 0)
        , testCase "fractional seconds" $ parseInstant "2026-10-01T00:00:00.000Z" @?= Just (utc 2026 10 1 0 0 0)
        , testCase "numeric offset" $ parseInstant "2026-09-05T12:00:00+02:00" @?= Just (utc 2026 9 5 10 0 0)
        , testCase "zero offset" $ parseInstant "2026-09-02T18:20:00+00:00" @?= Just (utc 2026 9 2 18 20 0)
        , testCase "plain date is 00:00 UTC" $ parseInstant "2026-10-01" @?= Just (utc 2026 10 1 0 0 0)
        , testCase "rejects free text" $ parseInstant "nonsense" @?= Nothing
        , testCase "rejects a relative time" $ parseInstant "in 2h 30m" @?= Nothing
        , testCase "rejects a clock time" $ parseInstant "16:20" @?= Nothing
        , testCase "rejects empty" $ parseInstant "" @?= Nothing
        , testCase "rejects overlong input" $ parseInstant ("2026-10-01T00:00:00." <> mconcat (replicate 50 "0") <> "Z") @?= Nothing
        , testCase "formats whole UTC seconds" $ formatInstant (addUTCTime 0.75 (utc 2026 12 17 12 2 11)) @?= "2026-12-17T12:02:11Z"
        , testCase "epoch seconds" $ posixSeconds 1788445200 @?= Just (utc 2026 9 3 14 20 0)
        , testCase "negative epoch seconds rejected" $ posixSeconds (-1) @?= Nothing
        , testCase "epoch seconds past 9999 rejected" $ posixSeconds 253402300800 @?= Nothing
        ]
    ]
  where
    deltas :: A.Value -> A.Parser [(Integer, Text)]
    deltas = A.withObject "golden" $ \o -> do
      items <- o A..: "deltas"
      mapM (A.withObject "delta" (\d -> (,) <$> d A..: "seconds" <*> d A..: "text")) items

-- | Time calculations: billing periods, relative deltas, instants in JSON
-- and local clock times. The current instant and the local zone are
-- always arguments.
module Nokori.Time
  ( calendarMonthUtc
  , humanizeDelta
  , humanizeAgo
  , formatClock
  , formatInstant
  , formatDate
  , parseInstant
  , posixSeconds
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  ( Day
  , NominalDiffTime
  , UTCTime (..)
  , ZonedTime
  , addUTCTime
  , diffUTCTime
  , formatTime
  , fromGregorian
  , defaultTimeLocale
  , toGregorian
  , zonedTimeToUTC
  )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Time.Zones (TZ, utcToLocalTimeTZ)

import Nokori.Model (Period (..), PeriodKind (..))

-- | The UTC calendar month that contains the instant: from 00:00 UTC on the
-- first (inclusive) to 00:00 UTC on the first of the next month (exclusive).
calendarMonthUtc :: UTCTime -> Period
calendarMonthUtc t =
  let (y, m, _) = toGregorian (utctDay t)
      (y', m') = if m == 12 then (y + 1, 1) else (y, m + 1)
  in Period CalendarMonthUtc (UTCTime (fromGregorian y m 1) 0) (UTCTime (fromGregorian y' m' 1) 0)

-- | Time until a reset, as the baseline printed it: @in 3d 2h@,
-- @in 2h 31m@, @in 31m@; @now@ from 60 seconds before to the instant
-- itself; @passed@ earlier than that. Seconds are truncated toward zero.
humanizeDelta :: UTCTime -> UTCTime -> Text
humanizeDelta now target
  | total <= 0 = if total < -60 then "passed" else "now"
  | days > 0 = "in " <> tshow days <> "d " <> tshow hours <> "h"
  | hours > 0 = "in " <> tshow hours <> "h " <> tshow minutes <> "m"
  | otherwise = "in " <> tshow minutes <> "m"
  where
    total = truncate (diffUTCTime target now) :: Integer
    (days, rest) = total `divMod` 86400
    (hours, rest') = rest `divMod` 3600
    minutes = rest' `div` 60

-- | The age of data: @45s ago@, @12m ago@, @2h 10m ago@, @3d 4h ago@. A
-- negative age (clock skew) counts as zero.
humanizeAgo :: NominalDiffTime -> Text
humanizeAgo age
  | s < 60 = tshow s <> "s ago"
  | s < 3600 = tshow (s `div` 60) <> "m ago"
  | s < 86400 = tshow (s `div` 3600) <> "h " <> tshow ((s `mod` 3600) `div` 60) <> "m ago"
  | otherwise = tshow (s `div` 86400) <> "d " <> tshow ((s `mod` 86400) `div` 3600) <> "h ago"
  where
    s = max 0 (truncate age) :: Integer

-- | @HH:MM@ in the given zone.
formatClock :: TZ -> UTCTime -> Text
formatClock tz t = T.pack (formatTime defaultTimeLocale "%H:%M" (utcToLocalTimeTZ tz t))

-- | An instant for JSON: UTC, whole seconds, @2026-12-17T12:02:11Z@.
formatInstant :: UTCTime -> Text
formatInstant t = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" t)

-- | A UTC date, @2026-12-01@.
formatDate :: Day -> Text
formatDate d = T.pack (formatTime defaultTimeLocale "%Y-%m-%d" d)

-- | An RFC 3339 instant with @Z@ or a numeric offset, optionally with
-- fractional seconds; or a plain date, read as 00:00 UTC. At most 64
-- characters.
parseInstant :: Text -> Maybe UTCTime
parseInstant t
  | T.length t > 64 = Nothing
  | otherwise =
      let s = T.unpack t
      in case iso8601ParseM s :: Maybe UTCTime of
           Just u -> Just u
           Nothing -> case iso8601ParseM s :: Maybe ZonedTime of
             Just z -> Just (zonedTimeToUTC z)
             Nothing -> (\d -> UTCTime d 0) <$> (iso8601ParseM s :: Maybe Day)

-- | Seconds since the Unix epoch, for payloads that use them. Bounded to
-- the years 1970 to 9999.
posixSeconds :: Integer -> Maybe UTCTime
posixSeconds n
  | n < 0 || n > 253402300799 = Nothing
  | otherwise = Just (addUTCTime (fromInteger n) (posixSecondsToUTCTime 0))

tshow :: Integer -> Text
tshow = T.pack . show

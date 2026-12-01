{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Simulates a full walk through the calendar for both a 25-day (pre-2025)
-- and 12-day (2025+) Advent season, ticking the same 'challengeCountdown'
-- alert used in production once a minute, and checks that it fires at
-- exactly the expected instants -- no more, no less.
module Main (main) where

import qualified Advent
import Control.Monad
import Control.Monad.Reader
import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time
import qualified Dhall as D
import GHC.Generics (Generic)
import Main.Commands (ChallengeEvent (..), challengeCountdown, eventCountdown)
import Numeric.Natural (Natural)
import qualified Numeric.Interval as I
import Numeric.Interval ((...))
import Santabot.Bot (Alert (..), Resp (..), RespType (..))
import Santabot.Days (daysForYear, mkDayForYear)
import Santabot.Run.IRC (respChunks, respRaw)
import System.Exit (exitFailure)

main :: IO ()
main = do
  failures <-
    fmap concat . sequence $
      [ testDaysForYear
      , testMkDayForYear
      , testCalendarWalk "12-day 2025 season" 2025 12
      , testCalendarWalk "25-day 2019 season" 2019 25
      , testCountdownConditions
      , testEitherOr
      , testEventCountdownWiring
      , testIrcResponseSplitting
      ]
  if null failures
    then putStrLn "All tests passed."
    else do
      putStrLn "FAILURES:"
      mapM_ (putStrLn . ("  - " ++)) failures
      exitFailure

expect :: String -> Bool -> IO [String]
expect msg ok = pure [msg | not ok]

testIrcResponseSplitting :: IO [String]
testIrcResponseSplitting =
  fmap concat . sequence $
    [ expect "short IRC responses keep their existing wire format" $
        concatMap (\kind -> chunks (R "#test" kind "hello")) kinds
          == ["PRIVMSG #test : hello", "PRIVMSG #test :\SOHACTION hello\SOH", "NOTICE  #test :hello"]
    , expect "a long leaderboard action splits without dropping any participant" $
        length actions > 1 && BS.concat (map actionBody actions) == T.encodeUtf8 board
    , expect "every leaderboard chunk is a complete IRC action with room for relay overhead" $
        all (\line -> BS.isPrefixOf actionPrefix line && BS.isSuffixOf "\SOH" line && BS.length line <= 382) actions
    , expect "hard splits keep UTF-8 intact inside a long word" $
        length unicodeChunks > 1
          && fmap T.concat (traverse (T.decodeUtf8' . BS.drop (BS.length noticePrefix)) unicodeChunks)
               == Right unicodeWord
          && all ((<= 382) . BS.length) unicodeChunks
    , expect "IRC splits prefer spaces between words" $
        chunks (R "#test" RTMessage (longWord <> " overrun"))
          == map (respRaw . R "#test" RTMessage) [longWord <> " ", "overrun"]
    , expect "embedded CR and LF become separate IRC messages" $
        chunks (R "#test" RTMessage "one\r\ntwo\rthree\n")
          == map (respRaw . R "#test" RTMessage) ["one", "two", "three"]
    , expect "a custom IRC byte limit applies to the complete outgoing frame" $
        let smaller = respChunks 96 boardResponse
         in length smaller > length actions
              && all ((<= 96) . BS.length) smaller
              && BS.concat (map actionBody smaller) == T.encodeUtf8 board
    ]
  where
    kinds = [RTMessage, RTAction, RTNotice]
    board = T.intercalate ", " ["{" <> T.pack (show place) <> "} Example Participant àá 00:09:59" | place <- [1 .. 15 :: Int]]
    chunks = respChunks 382
    boardResponse = R "#adventofcode" RTAction board
    actions = chunks boardResponse
    actionPrefix = "PRIVMSG #adventofcode :\SOHACTION "
    actionBody line = BS.drop (BS.length actionPrefix) (BS.init line)
    unicodeWord = T.replicate 200 "🎄"
    longWord = T.replicate 360 "x"
    noticePrefix = respRaw (R "#test" RTNotice "")
    unicodeChunks = chunks (R "#test" RTNotice unicodeWord)

-- * Santabot.Days boundary checks

testDaysForYear :: IO [String]
testDaysForYear =
  fmap concat . sequence $
    [ expect "daysForYear 2025 should have 12 days" $
        map Advent.dayInt (daysForYear 2025) == [1 .. 12]
    , expect "daysForYear 2024 should have 25 days" $
        map Advent.dayInt (daysForYear 2024) == [1 .. 25]
    , expect "daysForYear 2026 should have 12 days" $
        map Advent.dayInt (daysForYear 2026) == [1 .. 12]
    ]

testMkDayForYear :: IO [String]
testMkDayForYear =
  fmap concat . sequence $
    [ expect "mkDayForYear 2025 12 should succeed" $
        fmap Advent.dayInt (mkDayForYear 2025 12) == Just 12
    , expect "mkDayForYear 2025 13 should fail (no day 13 in 2025)" $
        mkDayForYear 2025 13 == Nothing
    , expect "mkDayForYear 2024 25 should succeed" $
        fmap Advent.dayInt (mkDayForYear 2024 25) == Just 25
    , expect "mkDayForYear 2024 26 should fail" $
        mkDayForYear 2024 26 == Nothing
    ]

-- * Full calendar-walk simulation of challengeCountdown

-- | Every event this bot is configured to send, mirroring the production
-- dhall config's @allChallengeEvents@.
allEvents :: S.Set ChallengeEvent
allEvents = S.fromList [minBound .. maxBound]

-- | The independently-computed ground truth: every instant the bot *should*
-- fire an alert for a season with puzzles on days @1 .. lastDay@ of December
-- of the given year. This is a literal, hardcoded restatement of the AoC
-- calendar facts -- deliberately NOT derived from 'daysForYear' or
-- 'mkDayForYear', so a regression in those (e.g. the day cap silently
-- reverting to 25 for a 12-day year) still shows up here as a mismatch
-- against 'challengeCountdown''s actual behavior.
expectedFirings :: Integer -> Int -> [LocalTime]
expectedFirings year lastDay =
  sort $ concatMap fireTimesFor [1 .. lastDay]
  where
    fireTimesFor n =
      [ LocalTime warnDay (TimeOfDay 23 0 0)
      , LocalTime warnDay (TimeOfDay 23 50 0)
      , LocalTime warnDay (TimeOfDay 23 59 0)
      , LocalTime startDay midnight
      ]
      where
        startDay = fromGregorian year 12 (fromIntegral n)
        warnDay
          | n == 1 = fromGregorian year 11 30
          | otherwise = fromGregorian year 12 (fromIntegral n - 1)

-- | Walk the alert's trigger minute-by-minute across the whole season
-- (with a half-second offset so no tick boundary lands exactly on a target
-- instant, which would double-count a firing straddling two ticks) and
-- record every instant it actually fired.
actualFirings :: S.Set ChallengeEvent -> Integer -> IO [LocalTime]
actualFirings evts year =
  case challengeCountdown evts :: Alert (ReaderT (S.Set Text) IO) of
    A{aTrigger} -> go aTrigger
  where
    start = LocalTime (fromGregorian year 11 25) (TimeOfDay 0 0 30)
    end = LocalTime (fromGregorian (year + 1) 1 2) (TimeOfDay 0 0 30)
    ticks = takeWhile (<= end) $ iterate (addLocalTime 60) start
    go :: (I.Interval LocalTime -> ReaderT (S.Set Text) IO (Maybe a)) -> IO [LocalTime]
    go aTrigger =
      fmap concat . forM (zip ticks (drop 1 ticks)) $ \(t0, t1) -> do
        r <- runReaderT (aTrigger (t0 ... t1)) S.empty
        -- ticks are offset 30s off the minute, so the target instant that
        -- fell inside this tick is always exactly 30s before its end
        pure [addLocalTime (-30) t1 | Just _ <- [r]]

testCalendarWalk :: String -> Integer -> Int -> IO [String]
testCalendarWalk label year lastDay = do
  let expected = expectedFirings year lastDay
  actual <- sort <$> actualFirings allEvents year
  let missing = filter (`notElem` actual) expected
      extra = filter (`notElem` expected) actual
  fmap concat . sequence $
    [ expect (label ++ ": missing expected firings " ++ show (take 5 missing)) $
        null missing
    , expect (label ++ ": unexpected extra firings " ++ show (take 5 extra)) $
        null extra
    ]

-- * dhall/package.dhall's countdownConditions ("exponential" year-round alert)
--
-- Guards against the "minDays"/"minSecs" comparison being backwards, which
-- silently suppressed every power-of-two countdown message except the
-- trivial "1 day left"/"1 second left" case, for the whole year, for every
-- puzzle release.

data CountdownConditions = CountdownConditions
  { ccPow2Days :: Natural -> Maybe Text
  , ccPow2Secs :: Natural -> Maybe Text
  }

countdownConditionsDecoder :: D.Decoder CountdownConditions
countdownConditionsDecoder =
  D.record $
    CountdownConditions
      <$> D.field "pow2Days" (D.function D.inject D.auto)
      <*> D.field "pow2Secs" (D.function D.inject D.auto)

testCountdownConditions :: IO [String]
testCountdownConditions = do
  CountdownConditions{ccPow2Days, ccPow2Secs} <-
    D.inputFile countdownConditionsDecoder "test/countdown-conditions.dhall"
  let day n = n * 86400
      expectText :: String -> Int -> Text
      expectText n p = T.pack ("2^" ++ show p ++ " " ++ n)
  fmap concat . sequence $
    [ expect ("pow2Days should fire at " ++ show n ++ " days out") $
      ccPow2Days (day n) == Just (expectText "days" p)
    | (n, p) <- [(64, 6), (32, 5), (16, 4), (8, 3), (4, 2), (2, 1), (1, 0)]
    ]
      ++ [ expect ("pow2Secs should fire at " ++ show n ++ " seconds out") $
           ccPow2Secs n == Just (expectText "seconds" p)
         | (n, p) <- [(65536, 16), (64, 6), (32, 5), (1, 0)]
         ]
      ++ [ expect "pow2Days should not fire at a non-power-of-two day count" $
           ccPow2Days (day 3) == Nothing
         , expect "pow2Secs should not fire at a non-power-of-two second count" $
           ccPow2Secs 3 == Nothing
         ]

-- * countdownConditions.eitherOr precedence

data EitherOrCheck = EitherOrCheck
  { onlyFMatches :: Maybe Text
  , overlapPrefersF :: Maybe Text
  , onlyGMatches :: Maybe Text
  , neitherMatches :: Maybe Text
  , realDaysWins :: Maybe Text
  , realSecsFallback :: Maybe Text
  , realNeitherMatches :: Maybe Text
  }
  deriving (Generic)

instance D.FromDhall EitherOrCheck

testEitherOr :: IO [String]
testEitherOr = do
  EitherOrCheck{..} <- D.inputFile D.auto "test/either-or-check.dhall"
  fmap concat . sequence $
    [ expect "eitherOr should use f's answer when only f matches" $
        onlyFMatches == Just "low"
    , expect "eitherOr should prefer f over g when both match" $
        overlapPrefersF == Just "low"
    , expect "eitherOr should fall back to g when only g matches" $
        onlyGMatches == Just "high"
    , expect "eitherOr should return Nothing when neither matches" $
        neitherMatches == Nothing
    , expect "eitherOr(pow2Days, pow2Secs) should prefer the day phrasing at an exact-day power of two" $
        realDaysWins == Just "2^6 days"
    , expect "eitherOr(pow2Days, pow2Secs) should fall back to the seconds phrasing off a day boundary" $
        realSecsFallback == Just "2^16 seconds"
    , expect "eitherOr(pow2Days, pow2Secs) should return Nothing when neither side matches" $
        realNeitherMatches == Nothing
    ]

-- * End-to-end wiring: eventCountdown driven by the real dhall predicate
--
-- Unlike 'testCountdownConditions' (which only checks the dhall functions in
-- isolation), this drives the actual 'Alert' produced by 'eventCountdown'
-- across a simulated year, using the real predicate loaded straight from
-- dhall (via 'eitherOr', exactly as production combines it) -- proving the
-- fix is correctly wired through 'eventCountdown''s own tick/guard/'secs'
-- logic, not just correct in isolation.

-- | Every distinct instant the real production predicate should fire at,
-- counting down to a Dec 1 release: the exact-day powers of two, and every
-- bare power-of-two second count reachable within a single Jan-Nov season.
-- Deliberately restated by hand (not derived from the dhall functions under
-- test) so a regression in either can't hide by agreeing with itself.
expectedEventCountdownThresholds :: [Natural]
expectedEventCountdownThresholds =
  [n * 86400 | n <- [1, 2, 4, 8, 16, 32, 64]] ++ [2 ^ p | p <- [0 .. 24 :: Int]]

-- | A handful of instants that are deliberately NOT powers of two (in either
-- days or raw seconds), to catch a predicate that fires too eagerly.
nonThresholds :: [Natural]
nonThresholds = [3, 5, 6, 7, 9, 10, 100, 100000, 3 * 86400, 5 * 86400, 20 * 86400]

testEventCountdownWiring :: IO [String]
testEventCountdownWiring = do
  predicate <-
    D.inputFile (D.function D.inject D.auto) "test/event-countdown-predicate.dhall" ::
      IO (Natural -> Maybe Text)
  case eventCountdown predicate :: Alert (ReaderT (S.Set Text) IO) of
    A{aTrigger} -> do
      let fires n = isJust <$> runReaderT (aTrigger (windowFor n)) S.empty
          -- a tight, half-second-offset window straddling the target instant
          -- so exactly one candidate integer-second countdown value falls
          -- inside it (matching eventCountdown's own [ceiling .. floor] scan)
          windowFor n =
            let target = addLocalTime (negate (fromIntegral n)) nextEventInstant
             in addLocalTime (-0.5) target ... addLocalTime 0.5 target
          nextEventInstant = LocalTime (fromGregorian 2026 12 1) midnight
      hits <- mapM fires expectedEventCountdownThresholds
      falsePositives <- mapM fires nonThresholds
      let missing = [n | (n, hit) <- zip expectedEventCountdownThresholds hits, not hit]
          spurious = [n | (n, hit) <- zip nonThresholds falsePositives, hit]
      fmap concat . sequence $
        [ expect ("eventCountdown should fire at thresholds " ++ show (take 5 missing) ++ " (seconds before release)") $
            null missing
        , expect ("eventCountdown fired at non-threshold instants " ++ show (take 5 spurious) ++ " (seconds before release)") $
            null spurious
        ]

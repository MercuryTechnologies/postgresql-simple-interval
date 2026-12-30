{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumDecimals #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

import qualified Control.Monad as Monad
import qualified Data.Attoparsec.ByteString.Char8 as Attoparsec
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Either as Either
import qualified Data.Int as Int
import qualified Data.Proxy as Proxy
import qualified Data.Time as Time
import qualified Database.Persist as Persist
import qualified Database.Persist.Sql as Persist
import qualified Database.PostgreSQL.Simple as Postgres
import qualified Database.PostgreSQL.Simple.Interval.Unstable as I
import qualified Database.PostgreSQL.Simple.ToField as Postgres
import qualified Test.Hspec as H
import qualified Test.QuickCheck as QuickCheck

main :: IO ()
main = H.hspec spec

spec :: H.Spec
spec = H.describe "Database.PostgreSQL.Simple.Interval" $ do
  H.describe "zero" $ do
    H.it "works" $ do
      I.zero `H.shouldBe` I.MkInterval 0 0 0

  H.describe "infinity" $ do
    H.it "works" $ do
      I.infinity `H.shouldBe` I.MkInterval maxBound maxBound maxBound

  H.describe "negativeInfinity" $ do
    H.it "works" $ do
      I.negativeInfinity `H.shouldBe` I.MkInterval minBound minBound minBound

  H.describe "add" $ do
    H.it "succeeds with no overflow" $ do
      let actual = I.add (I.MkInterval 1 2 3) (I.MkInterval 4 5 6)
      actual `H.shouldBe` Just (I.MkInterval 5 7 9)

    H.it "fails with positive month overflow" $ do
      let actual = I.add (I.fromMonths maxBound) (I.fromMonths 1)
      actual `H.shouldBe` Nothing

    H.it "fails with negative month overflow" $ do
      let actual = I.add (I.fromMonths minBound) (I.fromMonths (-1))
      actual `H.shouldBe` Nothing

    H.it "fails with positive day overflow" $ do
      let actual = I.add (I.fromDays maxBound) (I.fromDays 1)
      actual `H.shouldBe` Nothing

    H.it "fails with negative day overflow" $ do
      let actual = I.add (I.fromDays minBound) (I.fromDays (-1))
      actual `H.shouldBe` Nothing

    H.it "fails with positive microsecond overflow" $ do
      let actual = I.add (I.fromMicroseconds maxBound) (I.fromMicroseconds 1)
      actual `H.shouldBe` Nothing

    H.it "fails with negative microsecond overflow" $ do
      let actual = I.add (I.fromMicroseconds minBound) (I.fromMicroseconds (-1))
      actual `H.shouldBe` Nothing

    Monad.forM_ infinities $ \(name, infinity, opposite) -> do
      H.it ("keeps " <> name <> " when adding a finite interval") $ do
        I.add infinity (I.fromDays 1) `H.shouldBe` Just infinity
        I.add infinity (I.fromDays (-1)) `H.shouldBe` Just infinity
        I.add (I.fromDays 1) infinity `H.shouldBe` Just infinity
        I.add (I.fromDays (-1)) infinity `H.shouldBe` Just infinity

      H.it ("keeps " <> name <> " when adding it to itself") $ do
        I.add infinity infinity `H.shouldBe` Just infinity

      H.it ("fails when adding the opposite of " <> name) $ do
        I.add infinity opposite `H.shouldBe` Nothing

    H.it "fails when finite intervals add up to positive infinity" $ do
      I.add (I.MkInterval maxBound maxBound 0) (I.fromMicroseconds maxBound) `H.shouldBe` Nothing

    H.it "fails when finite intervals add up to negative infinity" $ do
      I.add (I.MkInterval minBound minBound 0) (I.fromMicroseconds minBound) `H.shouldBe` Nothing

    H.describe "addSaturating" $ do
      H.it "succeeds without saturating" $ do
        let actual = I.addSaturating (I.MkInterval 1 2 3) (I.MkInterval 4 5 6)
        actual `H.shouldBe` I.MkInterval 5 7 9

      H.it "succeeds with saturating positive month" $ do
        let actual = I.addSaturating (I.fromMonths maxBound) (I.fromMonths 1)
        actual `H.shouldBe` I.MkInterval maxBound 0 0

      H.it "succeeds with saturating negative month" $ do
        let actual = I.addSaturating (I.fromMonths minBound) (I.fromMonths (-1))
        actual `H.shouldBe` I.MkInterval minBound 0 0

      H.it "succeeds with saturating positive day" $ do
        let actual = I.addSaturating (I.fromDays maxBound) (I.fromDays 1)
        actual `H.shouldBe` I.MkInterval 0 maxBound 0

      H.it "succeeds with saturating negative day" $ do
        let actual = I.addSaturating (I.fromDays minBound) (I.fromDays (-1))
        actual `H.shouldBe` I.MkInterval 0 minBound 0

      H.it "succeeds with saturating positive microsecond" $ do
        let actual = I.addSaturating (I.fromMicroseconds maxBound) (I.fromMicroseconds 1)
        actual `H.shouldBe` I.MkInterval 0 0 maxBound

      H.it "succeeds with saturating negative microsecond" $ do
        let actual = I.addSaturating (I.fromMicroseconds minBound) (I.fromMicroseconds (-1))
        actual `H.shouldBe` I.MkInterval 0 0 minBound

      Monad.forM_ infinities $ \(name, infinity, opposite) -> do
        H.it ("keeps " <> name <> " when adding a finite interval") $ do
          I.addSaturating infinity (I.fromDays 1) `H.shouldBe` infinity
          I.addSaturating infinity (I.fromDays (-1)) `H.shouldBe` infinity
          I.addSaturating (I.fromDays 1) infinity `H.shouldBe` infinity
          I.addSaturating (I.fromDays (-1)) infinity `H.shouldBe` infinity

        H.it ("keeps " <> name <> " when adding it to itself") $ do
          I.addSaturating infinity infinity `H.shouldBe` infinity

        H.it ("returns zero when adding the opposite of " <> name) $ do
          I.addSaturating infinity opposite `H.shouldBe` I.zero

      H.it "saturates finite intervals to positive infinity" $ do
        I.addSaturating (I.MkInterval maxBound maxBound 0) (I.fromMicroseconds maxBound) `H.shouldBe` I.infinity

      H.it "saturates finite intervals to negative infinity" $ do
        I.addSaturating (I.MkInterval minBound minBound 0) (I.fromMicroseconds minBound) `H.shouldBe` I.negativeInfinity

  H.describe "fromMicroseconds" $ do
    H.it "works" $ do
      I.fromMicroseconds 1 `H.shouldBe` I.MkInterval 0 0 1

  H.describe "fromMilliseconds" $ do
    H.it "succeeds with no overflow" $ do
      I.fromMilliseconds 1 `H.shouldBe` Just (I.MkInterval 0 0 1e3)

    H.it "fails with overflow" $ do
      I.fromMilliseconds maxBound `H.shouldBe` Nothing

  H.describe "fromMillisecondsSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromMillisecondsSaturating 1 `H.shouldBe` I.MkInterval 0 0 1e3

    H.it "succeeds with saturating" $ do
      I.fromMillisecondsSaturating maxBound `H.shouldBe` I.MkInterval 0 0 9223372036854775807

  H.describe "fromMillisecondsLiteral" $ do
    H.it "succeeds" $ do
      I.fromMillisecondsLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 1e3

    H.it "succeeds with the maximum" $ do
      I.fromMillisecondsLiteral @9223372036854775 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 9223372036854775000

  H.describe "fromSeconds" $ do
    H.it "succeeds with no overflow" $ do
      I.fromSeconds 1 `H.shouldBe` Just (I.MkInterval 0 0 1e6)

    H.it "fails with overflow" $ do
      I.fromSeconds maxBound `H.shouldBe` Nothing

  H.describe "fromSecondsSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromSecondsSaturating 1 `H.shouldBe` I.MkInterval 0 0 1e6

    H.it "succeeds with saturating" $ do
      I.fromSecondsSaturating maxBound `H.shouldBe` I.MkInterval 0 0 9223372036854775807

  H.describe "fromSecondsLiteral" $ do
    H.it "succeeds" $ do
      I.fromSecondsLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 1e6

    H.it "succeeds with the maximum" $ do
      I.fromSecondsLiteral @9223372036854 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 9223372036854000000

  H.describe "fromMinutes" $ do
    H.it "succeeds with no overflow" $ do
      I.fromMinutes 1 `H.shouldBe` Just (I.MkInterval 0 0 60e6)

    H.it "fails with overflow" $ do
      I.fromMinutes maxBound `H.shouldBe` Nothing

  H.describe "fromMinutesSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromMinutesSaturating 1 `H.shouldBe` I.MkInterval 0 0 60e6

    H.it "succeeds with saturating" $ do
      I.fromMinutesSaturating maxBound `H.shouldBe` I.MkInterval 0 0 9223372036854775807

  H.describe "fromMinutesLiteral" $ do
    H.it "succeeds" $ do
      I.fromMinutesLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 60e6

    H.it "succeeds with the maximum" $ do
      I.fromMinutesLiteral @153722867280 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 9223372036800000000

  H.describe "fromHours" $ do
    H.it "succeeds with no overflow" $ do
      I.fromHours 1 `H.shouldBe` Just (I.MkInterval 0 0 3600e6)

    H.it "fails with overflow" $ do
      I.fromHours maxBound `H.shouldBe` Nothing

  H.describe "fromHoursSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromHoursSaturating 1 `H.shouldBe` I.MkInterval 0 0 3600e6

    H.it "succeeds with saturating" $ do
      I.fromHoursSaturating maxBound `H.shouldBe` I.MkInterval 0 0 9223372036854775807

  H.describe "fromHoursLiteral" $ do
    H.it "succeeds" $ do
      I.fromHoursLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 3600e6

    H.it "succeeds with the maximum" $ do
      I.fromHoursLiteral @2562047788 Proxy.Proxy `H.shouldBe` I.MkInterval 0 0 9223372036800000000

  H.describe "fromDays" $ do
    H.it "works" $ do
      I.fromDays 1 `H.shouldBe` I.MkInterval 0 1 0

  H.describe "fromWeeks" $ do
    H.it "succeeds with no overflow" $ do
      I.fromWeeks 1 `H.shouldBe` Just (I.MkInterval 0 7 0)

    H.it "fails with overflow" $ do
      I.fromWeeks maxBound `H.shouldBe` Nothing

  H.describe "fromWeeksSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromWeeksSaturating 1 `H.shouldBe` I.MkInterval 0 7 0

    H.it "succeeds with saturating" $ do
      I.fromWeeksSaturating maxBound `H.shouldBe` I.MkInterval 0 2147483647 0

  H.describe "fromWeeksLiteral" $ do
    H.it "succeeds" $ do
      I.fromWeeksLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 0 7 0

    H.it "succeeds with the maximum" $ do
      I.fromWeeksLiteral @306783378 Proxy.Proxy `H.shouldBe` I.MkInterval 0 2147483646 0

  H.describe "fromMonths" $ do
    H.it "works" $ do
      I.fromMonths 1 `H.shouldBe` I.MkInterval 1 0 0

  H.describe "fromYears" $ do
    H.it "succeeds with no overflow" $ do
      I.fromYears 1 `H.shouldBe` Just (I.MkInterval 12 0 0)

    H.it "fails with overflow" $ do
      I.fromYears maxBound `H.shouldBe` Nothing

  H.describe "fromYearsSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.fromYearsSaturating 1 `H.shouldBe` I.MkInterval 12 0 0

    H.it "succeeds with saturating" $ do
      I.fromYearsSaturating maxBound `H.shouldBe` I.MkInterval 2147483647 0 0

  H.describe "fromYearsLiteral" $ do
    H.it "succeeds" $ do
      I.fromYearsLiteral @1 Proxy.Proxy `H.shouldBe` I.MkInterval 12 0 0

    H.it "succeeds with the maximum" $ do
      I.fromYearsLiteral @178956970 Proxy.Proxy `H.shouldBe` I.MkInterval 2147483640 0 0

  H.describe "negate" $ do
    H.it "succeeds with no overflow" $ do
      I.negate (I.MkInterval 1 2 3) `H.shouldBe` Just (I.MkInterval (-1) (-2) (-3))

    H.it "fails with month overflow" $ do
      I.negate (I.MkInterval minBound 0 0) `H.shouldBe` Nothing

    H.it "fails with day overflow" $ do
      I.negate (I.MkInterval 0 minBound 0) `H.shouldBe` Nothing

    H.it "fails with microsecond overflow" $ do
      I.negate (I.MkInterval 0 0 minBound) `H.shouldBe` Nothing

    Monad.forM_ infinities $ \(name, infinity, opposite) -> do
      H.it ("flips " <> name) $ do
        I.negate infinity `H.shouldBe` Just opposite

    H.it "fails when negating a finite interval would be infinite" $ do
      I.negate (I.MkInterval (-maxBound) (-maxBound) (-maxBound)) `H.shouldBe` Nothing

  H.describe "negateSaturating" $ do
    H.it "succeeds without saturating" $ do
      I.negateSaturating (I.MkInterval 1 2 3) `H.shouldBe` I.MkInterval (-1) (-2) (-3)

    H.it "succeeds with saturating month" $ do
      I.negateSaturating (I.MkInterval minBound 0 0) `H.shouldBe` I.MkInterval maxBound 0 0

    H.it "succeeds with saturating day" $ do
      I.negateSaturating (I.MkInterval 0 minBound 0) `H.shouldBe` I.MkInterval 0 maxBound 0

    H.it "succeeds with saturating microsecond" $ do
      I.negateSaturating (I.MkInterval 0 0 minBound) `H.shouldBe` I.MkInterval 0 0 maxBound

    Monad.forM_ infinities $ \(name, infinity, opposite) -> do
      H.it ("flips " <> name) $ do
        I.negateSaturating infinity `H.shouldBe` opposite

    H.it "saturates a finite interval to infinity" $ do
      I.negateSaturating (I.MkInterval (-maxBound) (-maxBound) (-maxBound)) `H.shouldBe` I.infinity

  H.describe "intoTime" $ do
    H.it "works" $ do
      I.intoTime (I.MkInterval 1 2 3) `H.shouldBe` (Time.CalendarDiffDays 1 2, 0.000003)

  H.describe "fromTime" $ do
    H.it "succeeds with no overflow" $ do
      I.fromTime (Time.CalendarDiffDays 1 2) 0.000003 `H.shouldBe` Just (I.MkInterval 1 2 3)

    H.it "truncates extra precision" $ do
      I.fromTime mempty 0.0000009 `H.shouldBe` Just (I.MkInterval 0 0 0)

    H.it "truncates negative extra precision toward zero" $ do
      I.fromTime mempty (-0.0000009) `H.shouldBe` Just (I.MkInterval 0 0 0)
      I.fromTime mempty (-0.0000019) `H.shouldBe` Just (I.MkInterval 0 0 (-1))

    H.it "succeeds with a negative duration" $ do
      I.fromTime mempty (-1.5) `H.shouldBe` Just (I.MkInterval 0 0 (-1500000))

    H.it "fails with microsecond overflow" $ do
      I.fromTime mempty 9223372036854.775808 `H.shouldBe` Nothing

    H.it "fails with day overflow" $ do
      I.fromTime (Time.CalendarDiffDays 0 2147483648) 0 `H.shouldBe` Nothing

    H.it "fails with month overflow" $ do
      I.fromTime (Time.CalendarDiffDays 2147483648 0) 0 `H.shouldBe` Nothing

  H.describe "fromTimeSaturating" $ do
    H.it "works without saturating" $ do
      I.fromTimeSaturating (Time.CalendarDiffDays 1 2) 0.000003 `H.shouldBe` I.MkInterval 1 2 3

    H.it "truncates extra precision" $ do
      I.fromTimeSaturating mempty 0.0000009 `H.shouldBe` I.MkInterval 0 0 0

    H.it "truncates negative extra precision toward zero" $ do
      I.fromTimeSaturating mempty (-0.0000009) `H.shouldBe` I.MkInterval 0 0 0
      I.fromTimeSaturating mempty (-0.0000019) `H.shouldBe` I.MkInterval 0 0 (-1)

    H.it "works with a negative duration" $ do
      I.fromTimeSaturating mempty (-1.5) `H.shouldBe` I.MkInterval 0 0 (-1500000)

    H.it "works with saturating microseconds" $ do
      I.fromTimeSaturating mempty 9223372036854.775808 `H.shouldBe` I.MkInterval 0 0 maxBound

    H.it "works with saturating days" $ do
      I.fromTimeSaturating (Time.CalendarDiffDays 0 2147483648) 0 `H.shouldBe` I.MkInterval 0 maxBound 0

    H.it "works with saturating months" $ do
      I.fromTimeSaturating (Time.CalendarDiffDays 2147483648 0) 0 `H.shouldBe` I.MkInterval maxBound 0 0

  H.describe "scale" $ do
    H.describe "microseconds" $ do
      H.it "scales up" $ do
        I.scale 2 (I.MkInterval 0 0 1) `H.shouldBe` Just (I.MkInterval 0 0 2)

      H.it "scales down" $ do
        I.scale 0.5 (I.MkInterval 0 0 2) `H.shouldBe` Just (I.MkInterval 0 0 1)

      H.it "rounds down" $ do
        I.scale 0.4 (I.MkInterval 0 0 1) `H.shouldBe` Just (I.MkInterval 0 0 0)

      H.it "rounds up" $ do
        I.scale 0.6 (I.MkInterval 0 0 1) `H.shouldBe` Just (I.MkInterval 0 0 1)

      H.it "rounds half down to even" $ do
        I.scale 0.5 (I.MkInterval 0 0 1) `H.shouldBe` Just (I.MkInterval 0 0 0)

      H.it "rounds half up to even" $ do
        I.scale 0.5 (I.MkInterval 0 0 3) `H.shouldBe` Just (I.MkInterval 0 0 2)

      H.it "fails with overflow" $ do
        I.scale 2 (I.MkInterval 0 0 4611686018427387904) `H.shouldBe` Nothing

    H.describe "days" $ do
      H.it "scales up" $ do
        I.scale 2 (I.MkInterval 0 1 0) `H.shouldBe` Just (I.MkInterval 0 2 0)

      H.it "scales down" $ do
        I.scale 0.5 (I.MkInterval 0 2 0) `H.shouldBe` Just (I.MkInterval 0 1 0)

      H.it "converts fractional day into microseconds" $ do
        I.scale 0.5 (I.MkInterval 0 1 0) `H.shouldBe` Just (I.MkInterval 0 0 43200000000)

      H.it "fails with overflow" $ do
        I.scale 2 (I.MkInterval 0 1073741824 0) `H.shouldBe` Nothing

    H.describe "months" $ do
      H.it "scales up" $ do
        I.scale 2 (I.MkInterval 1 0 0) `H.shouldBe` Just (I.MkInterval 2 0 0)

      H.it "scales down" $ do
        I.scale 0.5 (I.MkInterval 2 0 0) `H.shouldBe` Just (I.MkInterval 1 0 0)

      H.it "converts fractional month into days" $ do
        I.scale 0.5 (I.MkInterval 1 0 0) `H.shouldBe` Just (I.MkInterval 0 15 0)

      H.it "converts fractional month into days and microseconds" $ do
        I.scaleSaturating 0.05 (I.MkInterval 1 0 0) `H.shouldBe` I.MkInterval 0 1 43200000000

      H.it "fails with overflow" $ do
        I.scale 2 (I.MkInterval 1073741824 0 0) `H.shouldBe` Nothing

    H.describe "infinities" $ do
      Monad.forM_ infinities $ \(name, infinity, opposite) -> do
        H.it ("keeps " <> name <> " with a positive factor") $ do
          I.scale 0.5 infinity `H.shouldBe` Just infinity
          I.scale 2 infinity `H.shouldBe` Just infinity

        H.it ("flips " <> name <> " with a negative factor") $ do
          I.scale (-0.5) infinity `H.shouldBe` Just opposite
          I.scale (-2) infinity `H.shouldBe` Just opposite

        H.it ("fails to scale " <> name <> " by zero") $ do
          I.scale 0 infinity `H.shouldBe` Nothing

      H.it "fails when scaling a finite interval would be positive infinity" $ do
        I.scale (-1) (I.MkInterval (-maxBound) (-maxBound) (-maxBound)) `H.shouldBe` Nothing

      H.it "fails when scaling a finite interval would be negative infinity" $ do
        I.scale 2 (I.MkInterval (-1073741824) (-1073741824) (-4611686018427387904)) `H.shouldBe` Nothing

  H.describe "scaleSaturating" $ do
    H.describe "microseconds" $ do
      H.it "scales up" $ do
        I.scaleSaturating 2 (I.MkInterval 0 0 1) `H.shouldBe` I.MkInterval 0 0 2

      H.it "scales down" $ do
        I.scaleSaturating 0.5 (I.MkInterval 0 0 2) `H.shouldBe` I.MkInterval 0 0 1

      H.it "rounds down" $ do
        I.scaleSaturating 0.4 (I.MkInterval 0 0 1) `H.shouldBe` I.MkInterval 0 0 0

      H.it "rounds up" $ do
        I.scaleSaturating 0.6 (I.MkInterval 0 0 1) `H.shouldBe` I.MkInterval 0 0 1

      H.it "rounds half down to even" $ do
        I.scaleSaturating 0.5 (I.MkInterval 0 0 1) `H.shouldBe` I.MkInterval 0 0 0

      H.it "rounds half up to even" $ do
        I.scaleSaturating 0.5 (I.MkInterval 0 0 3) `H.shouldBe` I.MkInterval 0 0 2

      H.it "saturates with overflow" $ do
        I.scaleSaturating 2 (I.MkInterval 0 0 4611686018427387904) `H.shouldBe` I.MkInterval 0 0 9223372036854775807

    H.describe "days" $ do
      H.it "scales up" $ do
        I.scaleSaturating 2 (I.MkInterval 0 1 0) `H.shouldBe` I.MkInterval 0 2 0

      H.it "scales down" $ do
        I.scaleSaturating 0.5 (I.MkInterval 0 2 0) `H.shouldBe` I.MkInterval 0 1 0

      H.it "converts fractional day into microseconds" $ do
        I.scaleSaturating 0.5 (I.MkInterval 0 1 0) `H.shouldBe` I.MkInterval 0 0 43200000000

      H.it "saturates with overflow" $ do
        I.scaleSaturating 2 (I.MkInterval 0 1073741824 0) `H.shouldBe` I.MkInterval 0 2147483647 0

    H.describe "months" $ do
      H.it "scales up" $ do
        I.scaleSaturating 2 (I.MkInterval 1 0 0) `H.shouldBe` I.MkInterval 2 0 0

      H.it "scales down" $ do
        I.scaleSaturating 0.5 (I.MkInterval 2 0 0) `H.shouldBe` I.MkInterval 1 0 0

      H.it "converts fractional month into days" $ do
        I.scaleSaturating 0.5 (I.MkInterval 1 0 0) `H.shouldBe` I.MkInterval 0 15 0

      H.it "converts fractional month into days and microseconds" $ do
        I.scaleSaturating 0.05 (I.MkInterval 1 0 0) `H.shouldBe` I.MkInterval 0 1 43200000000

      H.it "saturates with overflow" $ do
        I.scaleSaturating 2 (I.MkInterval 1073741824 0 0) `H.shouldBe` I.MkInterval 2147483647 0 0

    H.describe "infinities" $ do
      Monad.forM_ infinities $ \(name, infinity, opposite) -> do
        H.it ("keeps " <> name <> " with a positive factor") $ do
          I.scaleSaturating 0.5 infinity `H.shouldBe` infinity
          I.scaleSaturating 2 infinity `H.shouldBe` infinity

        H.it ("flips " <> name <> " with a negative factor") $ do
          I.scaleSaturating (-0.5) infinity `H.shouldBe` opposite
          I.scaleSaturating (-2) infinity `H.shouldBe` opposite

        H.it ("returns zero when scaling " <> name <> " by zero") $ do
          I.scaleSaturating 0 infinity `H.shouldBe` I.zero

      H.it "saturates a finite interval to positive infinity" $ do
        I.scaleSaturating 2 (I.MkInterval 1073741824 1073741824 4611686018427387904) `H.shouldBe` I.infinity

      H.it "saturates a finite interval to negative infinity" $ do
        I.scaleSaturating (-2) (I.MkInterval 1073741825 1073741825 4611686018427387905) `H.shouldBe` I.negativeInfinity

  H.describe "render" $ do
    H.it "works with zero" $ do
      let actual = Builder.toLazyByteString $ I.render I.zero
      actual `H.shouldBe` "@ 0 mon 0 day 0 hour 0 min 0 sec 0 us"

    H.it "works with positive components" $ do
      let actual = Builder.toLazyByteString . I.render $ I.MkInterval 1 2 3
      actual `H.shouldBe` "@ +1 mon +2 day 0 hour 0 min 0 sec +3 us"

    H.it "works with negative components" $ do
      let actual = Builder.toLazyByteString . I.render $ I.MkInterval (-3) (-2) (-1)
      actual `H.shouldBe` "@ -3 mon -2 day 0 hour 0 min 0 sec -1 us"

    H.it "works with time components" $ do
      let actual = Builder.toLazyByteString . I.render $ I.MkInterval 0 0 3723000004
      actual `H.shouldBe` "@ 0 mon 0 day +1 hour +2 min +3 sec +4 us"

  H.describe "parse" $ do
    H.it "fails with invalid input" $ do
      let actual = Attoparsec.parseOnly I.parse "invalid"
      actual `H.shouldBe` Left "Failed reading: empty"

    Monad.forM_
      [ "",
        "infinityx",
        "P",
        "PT",
        "P1DT",
        "P1W",
        "P1.5D",
        "@ ",
        "@ 1 month 2 days"
      ]
      $ \input -> do
        H.it ("fails with " <> show input) $ do
          let actual = Attoparsec.parseOnly I.parse input
          actual `H.shouldBe` Left "Failed reading: empty"

    H.it "succeeds with implicit positive infinity" $ do
      let actual = Attoparsec.parseOnly I.parse "infinity"
      actual `H.shouldBe` Right (I.MkInterval maxBound maxBound maxBound)

    H.it "succeeds with explicit positive infinity" $ do
      let actual = Attoparsec.parseOnly I.parse "+infinity"
      actual `H.shouldBe` Right (I.MkInterval maxBound maxBound maxBound)

    H.it "succeeds with negative infinity" $ do
      let actual = Attoparsec.parseOnly I.parse "-infinity"
      actual `H.shouldBe` Right (I.MkInterval minBound minBound minBound)

    H.describe "weeks" $ do
      H.it "succeeds with zero" $ do
        let actual = Attoparsec.parseOnly I.parse "0 weeks"
        actual `H.shouldBe` Right (I.MkInterval 0 0 0)

      H.it "succeeds with implicit positive" $ do
        let actual = Attoparsec.parseOnly I.parse "1 week"
        actual `H.shouldBe` Right (I.MkInterval 0 7 0)

      H.it "succeeds with explicit positive" $ do
        let actual = Attoparsec.parseOnly I.parse "+2 weeks"
        actual `H.shouldBe` Right (I.MkInterval 0 14 0)

      H.it "succeeds with negative" $ do
        let actual = Attoparsec.parseOnly I.parse "-3 weeks"
        actual `H.shouldBe` Right (I.MkInterval 0 (-21) 0)

      H.it "succeeds with verbose" $ do
        let actual = Attoparsec.parseOnly I.parse "@ 4 weeks"
        actual `H.shouldBe` Right (I.MkInterval 0 28 0)

    Monad.forM_ intervalStyles $ \(_, field) ->
      Monad.forM_ (examples <> infiniteExamples) $ \example -> do
        let input = field example
        H.it ("succeeds with " <> show input) $ do
          let actual = Attoparsec.parseOnly I.parse input
          actual `H.shouldBe` Right (exampleInterval example)

  H.describe "PersistField" $ do
    H.describe "toPersistValue" $ do
      H.it "produces an unescaped literal" $ do
        let actual = Persist.toPersistValue $ I.MkInterval 1 (-2) 3000004
        actual `H.shouldBe` Persist.PersistLiteral_ Persist.Unescaped "interval '@ +1 mon -2 day 0 hour 0 min +3 sec +4 us'"

    H.describe "fromPersistValue" $ do
      Monad.forM_ examples $ \example -> do
        let interval = exampleInterval example
        H.it ("round trips " <> show interval) $ do
          Persist.fromPersistValue (Persist.toPersistValue interval) `H.shouldBe` Right interval

      -- Literals are also accepted without the @interval '...'@ wrapper.
      Monad.forM_ examples $ \example -> do
        let input = examplePostgres example
        H.it ("succeeds with escaped literal " <> show input) $ do
          Persist.fromPersistValue (Persist.PersistLiteral_ Persist.Escaped input) `H.shouldBe` Right (exampleInterval example)

      H.it "fails with a value that is not a literal" $ do
        Persist.fromPersistValue (Persist.PersistText "1 day") `H.shouldSatisfy` Either.isLeft @_ @I.Interval

      H.it "fails with a malformed escaped literal" $ do
        Persist.fromPersistValue (Persist.PersistLiteral_ Persist.Escaped "invalid") `H.shouldSatisfy` Either.isLeft @_ @I.Interval

      H.it "fails with a malformed unescaped literal" $ do
        Persist.fromPersistValue (Persist.PersistLiteral_ Persist.Unescaped "interval 'invalid'") `H.shouldSatisfy` Either.isLeft @_ @I.Interval

  H.describe "PersistFieldSql" $ do
    H.it "uses the interval type" $ do
      Persist.sqlType (Proxy.Proxy :: Proxy.Proxy I.Interval) `H.shouldBe` Persist.SqlOther "interval"

  H.describe "round trip" $ do
    Monad.forM_ (examples <> infiniteExamples) $ \example -> do
      let interval = exampleInterval example
      let input = LazyByteString.toStrict . Builder.toLazyByteString $ I.render interval
      H.it ("succeeds with " <> show input) $ do
        let actual = Attoparsec.parseOnly I.parse input
        actual `H.shouldBe` Right interval

  H.describe "generated intervals" $ do
    H.it "round trip through render and parse" $ do
      QuickCheck.forAll genInterval $ \interval -> do
        let input = LazyByteString.toStrict . Builder.toLazyByteString $ I.render interval
        Attoparsec.parseOnly I.parse input `H.shouldBe` Right interval

    -- Connecting is slow, so share one connection between all of the intervals.
    H.aroundAll (Postgres.withConnect Postgres.defaultConnectInfo) $ do
      Monad.forM_ intervalStyles $ \(style, _) -> do
        H.it ("round trip through PostgreSQL with style " <> show style) $ \connection -> do
          QuickCheck.forAll genInterval $ \interval -> do
            actual <- Postgres.withTransaction connection $ do
              Monad.void $ Postgres.execute connection "set local intervalstyle = ?" [style]
              Postgres.query connection "select ?" [interval]
            actual `H.shouldBe` [Postgres.Only interval]

  H.describe "integration" $ do
    Monad.forM_ intervalStyles $ \(style, field) -> do
      H.describe ("with style " <> show style) $ do
        Monad.forM_ infinities $ \(name, infinity, _) -> do
          H.it ("round trips " <> name) $ do
            Postgres.withConnect Postgres.defaultConnectInfo $ \connection -> do
              actual <- Postgres.withTransaction connection $ do
                Monad.void $ Postgres.execute connection "set local intervalstyle = ?" [style]
                Postgres.query connection "select ?" [infinity]
              actual `H.shouldBe` [Postgres.Only infinity]

        Monad.forM_ examples $ \example -> do
          H.it ("round trips " <> show (field example)) $ do
            Postgres.withConnect Postgres.defaultConnectInfo $ \connection -> do
              let interval = exampleInterval example
              actual <- Postgres.withTransaction connection $ do
                Monad.void $ Postgres.execute connection "set local intervalstyle = ?" [style]
                Postgres.query connection "select ?, cast(? as text)" (interval, interval)
              actual `H.shouldBe` [(interval, field example)]

genInterval :: QuickCheck.Gen I.Interval
genInterval = I.MkInterval <$> genIntegral <*> genIntegral <*> genIntegral

-- | Generates numbers from the entire range of the type. Small numbers and the
-- bounds are unlikely to come up that way, so this also generates them
-- separately.
genIntegral :: (Bounded a, Integral a) => QuickCheck.Gen a
genIntegral =
  QuickCheck.oneof
    [ QuickCheck.chooseBoundedIntegral (minBound, maxBound),
      QuickCheck.arbitrarySizedIntegral,
      QuickCheck.elements [minBound, maxBound]
    ]

-- | The name of each infinity, its value, and the opposite infinity.
infinities :: [(String, I.Interval, I.Interval)]
infinities =
  [ ("positive infinity", I.infinity, I.negativeInfinity),
    ("negative infinity", I.negativeInfinity, I.infinity)
  ]

data IntervalStyle
  = Iso8601
  | Postgres
  | PostgresVerbose
  | SqlStandard
  deriving (Eq, Show)

instance Postgres.ToField IntervalStyle where
  toField style = Postgres.Plain $ case style of
    Iso8601 -> "iso_8601"
    Postgres -> "postgres"
    PostgresVerbose -> "postgres_verbose"
    SqlStandard -> "sql_standard"

data Example = MkExample
  { exampleInterval :: I.Interval,
    exampleIso8601 :: ByteString.ByteString,
    examplePostgres :: ByteString.ByteString,
    examplePostgresVerbose :: ByteString.ByteString,
    exampleSqlStandard :: ByteString.ByteString
  }
  deriving (Eq, Show)

intervalStyles :: [(IntervalStyle, Example -> ByteString.ByteString)]
intervalStyles =
  [ (Iso8601, exampleIso8601),
    (Postgres, examplePostgres),
    (PostgresVerbose, examplePostgresVerbose),
    (SqlStandard, exampleSqlStandard)
  ]

mkExample ::
  Int.Int32 ->
  Int.Int32 ->
  Int.Int64 ->
  ByteString.ByteString ->
  ByteString.ByteString ->
  ByteString.ByteString ->
  ByteString.ByteString ->
  Example
mkExample m d s iso8601 postgres postgresVerbose sqlStandard =
  MkExample
    { exampleInterval = I.MkInterval {I.months = m, I.days = d, I.microseconds = s},
      exampleIso8601 = iso8601,
      examplePostgres = postgres,
      examplePostgresVerbose = postgresVerbose,
      exampleSqlStandard = sqlStandard
    }

examples :: [Example]
examples =
  [ mkExample 0 0 0 "PT0S" "00:00:00" "@ 0" "0",
    mkExample 1 0 0 "P1M" "1 mon" "@ 1 mon" "0-1",
    mkExample (-1) 0 0 "P-1M" "-1 mons" "@ 1 mon ago" "-0-1",
    mkExample 3 0 0 "P3M" "3 mons" "@ 3 mons" "0-3",
    mkExample 6 0 0 "P6M" "6 mons" "@ 6 mons" "0-6",
    mkExample 12 0 0 "P1Y" "1 year" "@ 1 year" "1-0",
    mkExample (-12) 0 0 "P-1Y" "-1 years" "@ 1 year ago" "-1-0",
    mkExample 13 0 0 "P1Y1M" "1 year 1 mon" "@ 1 year 1 mon" "1-1",
    mkExample (-13) 0 0 "P-1Y-1M" "-1 years -1 mons" "@ 1 year 1 mon ago" "-1-1",
    mkExample 24 0 0 "P2Y" "2 years" "@ 2 years" "2-0",
    mkExample 0 1 0 "P1D" "1 day" "@ 1 day" "1 0:00:00",
    mkExample 0 (-1) 0 "P-1D" "-1 days" "@ 1 day ago" "-1 0:00:00",
    mkExample 0 2 0 "P2D" "2 days" "@ 2 days" "2 0:00:00",
    mkExample 0 7 0 "P7D" "7 days" "@ 7 days" "7 0:00:00",
    mkExample 0 0 1 "PT0.000001S" "00:00:00.000001" "@ 0.000001 secs" "0:00:00.000001",
    mkExample 0 0 (-1) "PT-0.000001S" "-00:00:00.000001" "@ 0.000001 secs ago" "-0:00:00.000001",
    mkExample 0 0 1e3 "PT0.001S" "00:00:00.001" "@ 0.001 secs" "0:00:00.001",
    mkExample 0 0 1e6 "PT1S" "00:00:01" "@ 1 sec" "0:00:01",
    mkExample 0 0 (-1e6) "PT-1S" "-00:00:01" "@ 1 sec ago" "-0:00:01",
    mkExample 0 0 2e6 "PT2S" "00:00:02" "@ 2 secs" "0:00:02",
    mkExample 0 0 60e6 "PT1M" "00:01:00" "@ 1 min" "0:01:00",
    mkExample 0 0 (-60e6) "PT-1M" "-00:01:00" "@ 1 min ago" "-0:01:00",
    mkExample 0 0 120e6 "PT2M" "00:02:00" "@ 2 mins" "0:02:00",
    mkExample 0 0 3600e6 "PT1H" "01:00:00" "@ 1 hour" "1:00:00",
    mkExample 0 0 (-3600e6) "PT-1H" "-01:00:00" "@ 1 hour ago" "-1:00:00",
    mkExample 0 0 7200e6 "PT2H" "02:00:00" "@ 2 hours" "2:00:00",
    mkExample 0 0 86400e6 "PT24H" "24:00:00" "@ 24 hours" "24:00:00",
    mkExample 1 1 1e6 "P1M1DT1S" "1 mon 1 day 00:00:01" "@ 1 mon 1 day 1 sec" "+0-1 +1 +0:00:01",
    mkExample (-1) (-1) (-1e6) "P-1M-1DT-1S" "-1 mons -1 days -00:00:01" "@ 1 mon 1 day 1 sec ago" "-0-1 -1 -0:00:01",
    mkExample (-1) 1 1e6 "P-1M1DT1S" "-1 mons +1 day 00:00:01" "@ 1 mon -1 days -1 sec ago" "-0-1 +1 +0:00:01",
    mkExample 1 (-1) 1e6 "P1M-1DT1S" "1 mon -1 days +00:00:01" "@ 1 mon -1 days 1 sec" "+0-1 -1 +0:00:01",
    mkExample 1 1 (-1e6) "P1M1DT-1S" "1 mon 1 day -00:00:01" "@ 1 mon 1 day -1 sec" "+0-1 +1 -0:00:01",
    mkExample 14 3 14706000007 "P1Y2M3DT4H5M6.000007S" "1 year 2 mons 3 days 04:05:06.000007" "@ 1 year 2 mons 3 days 4 hours 5 mins 6.000007 secs" "+1-2 +3 +4:05:06.000007",
    mkExample 0 (-1) (-3600e6) "P-1DT-1H" "-1 days -01:00:00" "@ 1 day 1 hour ago" "-1 1:00:00",
    mkExample 0 (-1) (-500000) "P-1DT-0.5S" "-1 days -00:00:00.5" "@ 1 day 0.5 secs ago" "-1 0:00:00.5",
    mkExample 0 (-1) 3600e6 "P-1DT1H" "-1 days +01:00:00" "@ 1 day -1 hours ago" "+0-0 -1 +1:00:00",
    mkExample 0 1 (-3600e6) "P1DT-1H" "1 day -01:00:00" "@ 1 day -1 hours" "+0-0 +1 -1:00:00",
    mkExample maxBound 0 0 "P178956970Y7M" "178956970 years 7 mons" "@ 178956970 years 7 mons" "178956970-7",
    mkExample minBound 0 0 "P-178956970Y-8M" "-178956970 years -8 mons" "@ 178956970 years 8 mons ago" "-178956970-8",
    mkExample 0 maxBound 0 "P2147483647D" "2147483647 days" "@ 2147483647 days" "2147483647 0:00:00",
    mkExample 0 minBound 0 "P-2147483648D" "-2147483648 days" "@ 2147483648 days ago" "-2147483648 0:00:00",
    mkExample 0 0 maxBound "PT2562047788H54.775807S" "2562047788:00:54.775807" "@ 2562047788 hours 54.775807 secs" "2562047788:00:54.775807",
    mkExample 0 0 minBound "PT-2562047788H-54.775808S" "-2562047788:00:54.775808" "@ 2562047788 hours 54.775808 secs ago" "-2562047788:00:54.775808"
  ]

-- | PostgreSQL 15 and 16 write out infinities in full, like any other interval.
-- Later versions write @infinity@ and @-infinity@ instead.
infiniteExamples :: [Example]
infiniteExamples =
  [ mkExample maxBound maxBound maxBound "P178956970Y7M2147483647DT2562047788H54.775807S" "178956970 years 7 mons 2147483647 days 2562047788:00:54.775807" "@ 178956970 years 7 mons 2147483647 days 2562047788 hours 54.775807 secs" "+178956970-7 +2147483647 +2562047788:00:54.775807",
    mkExample minBound minBound minBound "P-178956970Y-8M-2147483648DT-2562047788H-54.775808S" "-178956970 years -8 mons -2147483648 days -2562047788:00:54.775808" "@ 178956970 years 8 mons 2147483648 days 2562047788 hours 54.775808 secs ago" "-178956970-8 -2147483648 -2562047788:00:54.775808"
  ]

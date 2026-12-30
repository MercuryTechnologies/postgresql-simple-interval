# postgresql-simple-interval

A simple interval type for PostgreSQL. It keeps months, days, and microseconds
separate, just like PostgreSQL does, so intervals round trip without losing
information.

## Usage

``` haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Database.PostgreSQL.Simple as Postgres
import qualified Database.PostgreSQL.Simple.Interval as Interval

main :: IO ()
main = do
  connection <- Postgres.connectPostgreSQL "host=localhost user=postgres"
  let interval = Interval.MkInterval {Interval.months = 1, Interval.days = 2, Interval.microseconds = 3000000}
  [Postgres.Only result] <- Postgres.query connection "select ? + interval '1 day'" [interval]
  print (result :: Interval.Interval)
  -- MkInterval {months = 1, days = 3, microseconds = 3000000}
```

The `Interval` type also has `PersistField` and `PersistFieldSql` instances, so
you can use it as a field type with [Persistent](https://hackage.haskell.org/package/persistent).

## Requirements

You need PostgreSQL 15 or newer for all intervals to round trip. Older versions
can't correctly parse some of them. See the documentation for the `Interval`
type for details.

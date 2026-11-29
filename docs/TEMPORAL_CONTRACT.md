# The temporal contract

This document states what a period means in this database, frequency by frequency, and which column
you may join on.

The failure it guards against produces no error message. Publishers do not agree on which day of the
month a monthly observation is dated to. An exact-date join between two monthly series can therefore
return **zero rows**: no warning and no partial sample, just an empty estimation sample.

## The three columns

Every published observation carries three dates. They answer different questions, and only the
normalized ones are join keys.

| Column | What it is | Join on it? |
|---|---|---|
| `period` | **The date the publisher printed.** It is part of the observation key and is never rewritten. | **No.** |
| `period_start` | The first day of the interval the observation covers. | **Yes.** This is the canonical key. |
| `period_end` | The last day of that interval. | Yes, if you prefer end-dating. Be consistent. |

`period` is kept rather than corrected, on purpose:

- It is half of the natural key `(series_id, period)` that series identifiers are built on.
- It is the evidence of what the source actually published.

Normalizing it in place would retire identifiers to fix a problem that a second column already
solves.

## Why `period` is not a join key

Monthly series in the sources use different conventions:

- some are dated to the last day of the month, others to the first day;
- a few use neither;
- some series change convention **inside their own history**.

That has two silent consequences:

- **Across series**, an exact-date join can find no matches at all. A price index dated to day 1 and
  an exchange rate dated to month end share every month and no dates.
- **Within a series**, a time index that alternates between the first and the last day of the month
  is not regular. `lag()`, `diff()` and seasonal routines will accept it and return the wrong answer.

`period_start` and `period_end` are immune to both. They describe the same month whichever day the
publisher printed.

## The interval, per frequency

`period_start` and `period_end` are derived from the series' declared frequency. The exception is a
publisher that states an interval the frequency cannot imply, whose opening date is stored in
`canonical.series_period_bounds`. A stored bound always wins. Two shapes have one:

- an irregular published interval (CUADRO 11's "Enero/Junio"), which closes on the parsed date;
- a fiscal year (the insurance annex's "Ejercicio 2023-2024", parsed as 30 June 2024 at frequency
  `annual`), which opens on 1 July of the first year and closes one year later less a day. A label
  that does not name one exercise closing on the printed date stops the release.

| Frequency | `period_start` | `period_end` |
|---|---|---|
| `annual` | 1 January (1 July for a stored fiscal year) | 31 December (30 June for a stored fiscal year) |
| `semiannual` | 1 January or 1 July | 30 June or 31 December |
| `quarterly` | first day of the quarter | last day of the quarter |
| `monthly`, `monthly_survey` | first day of the month | last day of the month |
| `daily`, `irregular_daily` | the parsed date | the parsed date |
| anything else | the parsed date | the parsed date |

A frequency the contract does not name falls through to the parsed date on both bounds. That is a
one-day interval, and it is deliberately honest rather than a guess: no daily interpretation is
manufactured for a lower-frequency observation.

The rule is written once, in `series_period_bounds_sql()` (`scripts/01_utils.R`). Every carrier that
publishes the bounds uses it, so there is one rule and no copies to disagree.

## Where the columns are

They are on every published observation interface:

- `main.v_series_research`, the research extraction interface;
- `main.v_series_latest` and `main.v_publisher_statement_latest`;
- `main.v_series_observations`, with its `_all` and `_history` variants;
- `main.series_as_of_date(d)` and `main.series_statement_as_of_date(d)`;
- the `catalog`, `explore` and `research` schemas, as `reference_period_start` /
  `reference_period_end`.

## Using it

```r
source("scripts/05_query_helpers.R")
con <- open_macro_database()

# One column per series, one row per month, on the canonical key.
sample <- series_wide(
  con,
  c("<price_index_series_id>", "<exchange_rate_series_id>"),
  key = "period_start"
)
```

`series_wide()` has no default `key`. That is deliberate: choosing the key is the decision that goes
wrong, and a helper that picked one would be making it silently. Passing `key = "period"` is a hard
error that explains why.

The same function also refuses three other things, because in each a value would otherwise be chosen
for you:

- combining frequencies without an explicit alignment rule;
- aligning an observation whose interval straddles two calendar periods of the target frequency (a
  July-June fiscal year aligned to annual), since flooring either bound picks a year for it;
- pivoting a series that has two observations in one normalized period.

## What the release enforces

`validate_temporal_contract()` (`scripts/04_validate.R`) runs on every build:

| Check | Severity |
|---|---|
| `period_start <= period <= period_end`, both bounds present | **error** |
| `(series_id, period_start)` unique | **error** |
| A research-eligible series changes convention inside its own history | **error** |
| Any other series changes convention inside its own history | warning + worklist |

Mixed-convention series outside the research layer are a real property of the sources. The
normalized bounds make them safe to join, so they do not block publication. They are instead ranked
in `outputs/temporal_convention_worklist.csv` by what a wrong lag would cost. The check becomes an
error for exactly the series a reviewer has admitted to the research layer, which is where a wrong
lag would reach an estimate.

## What the bounds do not settle

Knowing that a series changes convention is not knowing why. A layout change in the workbook is
harmless. A genuine change of observation timing is not: a series that moved from a period average to
an end-of-period reading changed what it measures. That is a methodology regime
(`config/methodology_regimes.csv`), not a date to normalize, and separating the two needs economic
review.

The normalized bounds make such series safe to *join*. They do not make them safe to assume
comparable across the break.

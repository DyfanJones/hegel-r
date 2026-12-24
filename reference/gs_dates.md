# Factors, dates and date-times

Each generator makes a single value. Use
[`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
for longer vectors, or
[`gs_data_frames()`](https://dyfanjones.github.io/hegel-r/reference/gs_data_frames.md)
for columns.

## Usage

``` r
gs_factors(levels, ordered = FALSE, allow_na = FALSE)

gs_dates(
  min_value = NULL,
  max_value = NULL,
  weekdays = NULL,
  months = NULL,
  allow_na = FALSE
)

gs_datetimes(
  min_value = NULL,
  max_value = NULL,
  tz = "UTC",
  precision = "seconds",
  allow_na = FALSE
)
```

## Arguments

- levels:

  Levels of the factor.

- ordered:

  If `TRUE`, make ordered factors.

- allow_na:

  If `TRUE`, `NA` can be generated.

- min_value, max_value:

  Earliest and latest value: a date or date-time, or a string that can
  be converted to one. Strings for `gs_datetimes()` are read in `tz`. By
  default, from the year 1 to 9999.

- weekdays, months:

  Limit dates to these weekdays (1 is Monday and 7 is Sunday) or months
  (1 to 12).

- tz:

  Time zone of the result.

- precision:

  `"seconds"`, `"milliseconds"`, `"minutes"` or `"hours"`. R stores
  times as numbers that can't hold every fraction of a second exactly.

## Value

A generator.

## Details

Dates and times include ones that often cause bugs, such as leap days,
the ends of years, and moments when clocks change. Failures shrink
towards the first level, or towards the start of the year 2000.

`gs_datetimes()` is much slower over a long period, as the engine looks
for clock changes in every time zone. If a test is slow, set limits of a
few years.

## Examples

``` r
hegel_examples(gs_factors(c("low", "high")), 2)
#> [[1]]
#> [1] low
#> Levels: low high
#> 
#> [[2]]
#> [1] low
#> Levels: low high
#> 
hegel_examples(gs_dates("2026-01-01", "2026-12-31", weekdays = 1:5), 3)
#> [[1]]
#> [1] "2026-01-01"
#> 
#> [[2]]
#> [1] "2026-12-31"
#> 
#> [[3]]
#> [1] "2026-06-26"
#> 
hegel_examples(gs_datetimes(tz = "Europe/London"), 3)
#> [[1]]
#> [1] "2000-01-01 GMT"
#> 
#> [[2]]
#> [1] "9999-12-31 23:59:59 GMT"
#> 
#> [[3]]
#> [1] "2000-01-01 00:01:07 GMT"
#> 
```

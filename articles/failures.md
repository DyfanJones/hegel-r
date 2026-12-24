# When a test fails

``` r

library(hegel)
```

## Read the failure

``` r

average <- function(x) sum(x) / length(x)

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(-100, 100)))
  result <- average(x)
  tc$note(paste("average:", result))
  stopifnot(result >= -100, result <= 100)
})
```

    ## Error in `test_fn()`:
    ## ! x <- integer(0)
    ## average: NaN
    ## result >= -100 is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAEAAAABAA=="

From top to bottom, that shows:

1.  **The input**, as R code you can paste into the console.
2.  **Your notes.** `tc$note()` is only shown for the failure, so use it
    freely.
3.  **The error** from your test.
4.  **A code** to run this input again.

The input has been shrunk, so everything left in it probably matters.
Here, the average of nothing is `NaN`.

## Fix it

Add the code to run only that input while you work:

``` r

hegel_test(
  function(tc) { ... },
  reproduce_failure = "AAEA..."
)
```

When it no longer fails, you get an error as a reminder to remove the
code. Codes depend on your test and on the version of Hegel, so they
aren’t for keeping. To always try an input, write it out:

``` r

average <- function(x) if (length(x)) sum(x) / length(x) else NA_real_

hegel_test(
  function(tc) {
    x <- tc$draw(gs_vectors(gs_integers(-100, 100)))
    result <- average(x)
    stopifnot(is.na(result) || abs(result) <= 100)
  },
  explicit_test_cases = list(list(x = integer()))
)
```

## It fails on some runs and not others

New inputs are tried on every run, so a rare bug doesn’t always turn up.
It is still a bug. Use the code from the failure to get it back.

On CI, and under `R CMD check`, inputs are the same each time. If you
want that on your machine, set `seed = 1`. To look harder, set
`test_cases = 10000`.

To make hegel try past failures first, give it somewhere to save them:

``` r

hegel_test(test, database = ".hegel", database_key = "average")
```

Add `.hegel` to `.gitignore` and `.Rbuildignore`.

## Too many inputs were rejected

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_integers())
  tc$assume(x %% 1000 == 7)
  stopifnot(x %% 10 == 7)
})
```

    ## Error:
    ## ! FailedHealthCheck: FilterTooMuch — it looks like this test is filtering out too many inputs. 50 inputs were rejected by assume() or a filter while only 1 valid inputs were generated. If this is expected, suppress the FilterTooMuch health check with the suppress_health_check setting.

`tc$assume()` throws away inputs that don’t fit, and here that is nearly
all of them. Build the ones you want instead:

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_integers(-1000, 1000) |> gs_map(\(n) n * 1000 + 7))
  stopifnot(x %% 10 == 7)
})
```

## Is it testing what you think?

A test can pass because it never tries anything interesting. Record what
happened, and ask for a summary:

``` r

hegel_test(
  function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    tc$event(if (length(x) == 0) "empty" else if (anyDuplicated(x)) "repeats" else "unique")
    stopifnot(length(rev(x)) == length(x))
  },
  show_statistics = TRUE
)
```

    ## Statistics (over 100 test cases):
    ##   * empty: 3.0% of test cases
    ##   * repeats: 68.0% of test cases
    ##   * unique: 29.0% of test cases
    ##   - during generate phase (0.0111 seconds):
    ##     - Typical runtimes: < 1ms
    ##     - 100 passing, 0 failing, and 0 invalid test cases
    ## 
    ##   - Stopped because settings.test_cases=100

If something matters but rarely comes up, change the generator. A
smaller range, such as `gs_integers(0, 5)`, gives more repeats.

## More than one bug

By default, a run stops after one bug. `report_multiple_failures = TRUE`
keeps looking and reports each one, but runs your test many more times.

## Slow tests

- Run fewer cases with `test_cases = 20`.
- Combine `expect_*()` calls. Each takes about a millisecond, far longer
  than making the input.
- Limit
  [`gs_datetimes()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  to a few years.
- Limit sizes with `max_size` or `max_rows`.

## Settings for every test

Set an environment variable, such as `HEGEL_TEST_CASES=1000`, or name a
group of settings and choose it when you need it:

``` r

register_profile("thorough", hegel_settings(test_cases = 5000))

hegel_test(
  function(tc) {
    x <- tc$draw(gs_integers())
    stopifnot(identical(-(-x), x))
  },
  profile = "thorough"
)
```

See
[`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md)
for the rest.

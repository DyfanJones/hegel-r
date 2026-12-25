# Settings for a run

Hegel's engine works out the settings. It starts from a profile, then
applies `hegel.toml` and the `HEGEL_*` environment variables, and
finally anything given here. Arguments left as `NULL` keep the engine's
value. The names and values are the same as in `hegel.toml`. Hegel's
[settings
reference](https://hegel.readthedocs.io/en/latest/reference/settings.html)
has the details, with examples in Python.

## Usage

``` r
hegel_settings(
  test_cases = NULL,
  seed = NULL,
  derandomize = NULL,
  database = NULL,
  database_key = NULL,
  verbosity = NULL,
  phases = NULL,
  suppress_health_check = NULL,
  report_multiple_failures = NULL,
  stop_on_first_failure = NULL,
  show_statistics = NULL,
  print_blob = NULL,
  nondeterminism_strictness = NULL,
  backend = NULL,
  unbounded_choices = NULL,
  profile = NULL
)
```

## Arguments

- test_cases:

  Number of test cases to run. The engine's default is 100.

- seed:

  A whole number to get the same inputs every time, or `"none"`. Use a
  string for seeds above 2^53.

- derandomize:

  If `TRUE`, use the same inputs on every run.

- database:

  Where to save failures so that later runs try them first: a path,
  `"default"` or `"disabled"`.

- database_key:

  A name for this test, which must not change between runs. Failures are
  saved under it, and it decides the inputs when `derandomize` is
  `TRUE`. By default, it is made from the test file and the description
  in
  [`test_that()`](https://testthat.r-lib.org/reference/test_that.html),
  so you rarely need to set it. Several runs in one test are numbered in
  order.

- verbosity:

  `"quiet"`, `"normal"`, `"verbose"` or `"debug"`.

- phases:

  Which phases to run: any of `"explicit"`, `"reuse"`, `"generate"`,
  `"target"` and `"shrink"`.

- suppress_health_check:

  Health checks to turn off: `"all"`, or any of `"filter_too_much"`,
  `"too_slow"`, `"test_cases_too_large"` and
  `"large_initial_test_case"`.

- report_multiple_failures:

  If `TRUE`, keep looking after the first failure and report each
  distinct one. This runs the test many more times.

- stop_on_first_failure:

  If `FALSE`, use all of `test_cases` before reporting a failure.

- show_statistics:

  If `TRUE`, print a summary of the run, including anything recorded
  with `tc$event()`.

- print_blob:

  If `TRUE`, failures include a code to reproduce them.

- nondeterminism_strictness:

  What to do when a test gives different results for the same input:
  `"quiet"`, `"warn"` or `"error"`.

- backend:

  `"default"` or `"urandom"`.

- unbounded_choices:

  If `TRUE`, remove the limit on how much data a test case can draw.

- profile:

  Name of the profile to start from. `NULL` uses the default.

## Value

An object of class `hegel_settings`.

## Details

On a CI server the engine uses its `ci` profile, where inputs are the
same on every run. Elsewhere they are different each time.

## A `hegel.toml` file

To change settings for a whole package, put `hegel.toml` in
`tests/testthat`:

    [profiles.development]
    test_cases = 200

    [profiles.ci]
    test_cases = 50

Hegel looks in the working directory and then in each folder above it,
and reads the file once per session.

## Differences in R

CRAN has rules that Hegel's defaults would break, so:

- Failures are only saved between runs if you set `database`. Hegel's
  default is to write to `.hegel` in the working directory.

- Inputs are also fixed under `R CMD check`, unless `NOT_CRAN` is
  `true`.

## Examples

``` r
hegel_settings(test_cases = 500, seed = 1)
#> <hegel_settings> 
#>   test_cases = 500
#>   seed = 1
```

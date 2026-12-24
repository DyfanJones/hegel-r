# Using hegel with testthat

You don’t have to choose between hegel and testthat. testthat runs your
tests and reports on them. hegel supplies the inputs.

## Adding a property to a test

An ordinary test checks examples you thought of.
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
checks a rule for many inputs you didn’t. Both can go in the same test:

``` r

library(testthat)
library(hegel)

my_rev <- function(x) x[length(x):1]

test_that("my_rev() reverses a vector", {
  expect_equal(my_rev(1:3), 3:1)
})
```

    ## Test passed with 1 success 🥇.

That passes, but there is a bug. The rule finds it:

``` r

try(silent = TRUE, test_that("my_rev() keeps the length", {
  hegel_test(function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    expect_length(my_rev(x), length(x))
  })
}))
```

    ## ── Failure: my_rev() keeps the length ──────────────────────────────────────────
    ## x <- integer(0)
    ## Expected `my_rev(x)` to have length 0.
    ## Actual length: 1.
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAEAAAABAA=="

([`try()`](https://rdrr.io/r/base/try.html) is only there so that this
page can be built.)

`length(x):1` counts from 0 up to 1 when `x` is empty. The first line of
the failure is the input, and you can paste it into the console. The
rest is testthat’s own message.

- `tc` is the test case: one attempt at running the test. `tc$draw()`
  asks for a value.
- `gs_vectors(gs_integers())` is a generator. It describes the values to
  try.
- [`expect_length()`](https://testthat.r-lib.org/reference/expect_length.html)
  is testthat’s. Any expectation works, and so does
  [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html).

A call to
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
counts as one expectation, however many inputs it tries.

## Fixing a failure

Copy the code at the end of the failure to run just that input again:

``` r

hegel_test(
  function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    expect_length(my_rev(x), length(x))
  },
  reproduce_failure = "AXic..."
)
```

Once it’s fixed, keep the input as an explicit test case. It is always
tried, and the name matches the variable in your test:

``` r

my_rev <- function(x) x[rev(seq_along(x))]

test_that("my_rev() keeps the length", {
  hegel_test(
    function(tc) {
      x <- tc$draw(gs_vectors(gs_integers()))
      expect_length(my_rev(x), length(x))
    },
    explicit_test_cases = list(list(x = integer()))
  )
})
```

    ## Test passed with 1 success 🎊.

## Repeatable results

On your machine, inputs are different on every run, which is how new
bugs turn up. On CI, and in CRAN’s checks, they are the same every time,
so an unrelated change won’t fail because of an unlucky input. To fix
them yourself, use `hegel_test(..., seed = 42)`.

## Things to avoid

**Snapshots inside a property.**
[`expect_snapshot()`](https://testthat.r-lib.org/reference/expect_snapshot.html)
would save a snapshot for every input. Put it around
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md),
or use it in a separate test.

**[`skip()`](https://testthat.r-lib.org/reference/skip.html) for inputs
you don’t want.** It skips the whole
[`test_that()`](https://testthat.r-lib.org/reference/test_that.html)
block. Use `tc$assume()` to leave out one input:

``` r

test_that("dividing and multiplying cancel out", {
  hegel_test(function(tc) {
    x <- tc$draw(gs_integers(-100, 100))
    y <- tc$draw(gs_integers(-100, 100))
    tc$assume(y != 0)
    expect_equal(x / y * y, x)
  })
})
```

    ## Test passed with 1 success 🌈.

**Many expectations in a property that runs thousands of times.** Each
expectation takes about a millisecond, far longer than making the input.
Combine them into one, or use
[`stopifnot()`](https://rdrr.io/r/base/stopifnot.html).

## Slow tests

hegel tries 100 inputs by default. Change it for one test with
`test_cases = 20`, or for a whole run with the environment variable
`HEGEL_TEST_CASES`.

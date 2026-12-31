# Run a property-based test

Calls `test_fn` many times with a [test
case](https://dyfanjones.github.io/hegel-r/reference/test_case.md). The
function draws values from it and checks something that should hold for
all of them. If it fails, Hegel shrinks the values to the smallest ones
that still fail, and shows those together with your test's own error.

## Usage

``` r
hegel_test(
  test_fn,
  ...,
  settings = NULL,
  reproduce_failure = NULL,
  explicit_test_cases = list()
)
```

## Arguments

- test_fn:

  A function whose first argument is a test case.

- ...:

  Settings, passed to
  [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).
  They take priority over `settings`.

- settings:

  Settings from
  [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).

- reproduce_failure:

  One or more codes from earlier failures.

- explicit_test_cases:

  A list of test cases to run first. Each is a list of values, given to
  draws by name, or in order if they aren't named.

## Value

`NULL`, invisibly.

## Details

Any error is a failure, which includes testthat's `expect_*()` functions
and [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html). Ending with
something that is `FALSE`, such as `x > 5`, is a failure too, as it is
easy to forget [`stopifnot()`](https://rdrr.io/r/base/stopifnot.html).
Use [`invisible()`](https://rdrr.io/r/base/invisible.html) if it isn't
one. Any other value is ignored.

Inside
[`test_that()`](https://testthat.r-lib.org/reference/test_that.html), a
run counts as one expectation however many test cases it had. Anywhere
else, a failure is an ordinary error.

## Reproducing a failure

A failure ends with a code. Pass it as `reproduce_failure` to run just
that test case again while you fix it. If it no longer fails you get an
error, as a reminder to remove it. To keep a case for good, use
`explicit_test_cases`.

## Random numbers

R's random numbers are reset before each test case, so a test that uses
[`runif()`](https://rdrr.io/r/stats/Uniform.html) or
[`sample()`](https://rdrr.io/r/base/sample.html) gets the same numbers
each time and can be shrunk. To choose the numbers, call
[`set.seed()`](https://rdrr.io/r/base/Random.html) in the test. To try
different ones in each test case, see
[`gs_seeds()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md).
Your session's random state is restored afterwards.

## See also

[`hegel_stateful()`](https://dyfanjones.github.io/hegel-r/reference/hegel_stateful.md)
for testing a sequence of actions.

## Examples

``` r
hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  stopifnot(identical(rev(rev(x)), x))
})

# A bug: unique() drops duplicates
my_sort <- function(x) sort(unique(x))
try(hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  stopifnot(length(my_sort(x)) == length(x))
}))
#> Error in test_fn(tc) : x <- c(0L, 0L)
#> length(my_sort(x)) == length(x) is not TRUE
#> 
#> To reproduce this failure, add this argument to hegel_test():
#>     reproduce_failure = "AXicY2VgYGBkZOBiZEBhMAAAAd8AIQ=="

# Always try a case you know is tricky
hegel_test(
  function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    stopifnot(length(sort(x)) == length(x))
  },
  test_cases = 200,
  explicit_test_cases = list(list(x = integer()))
)
```

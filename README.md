# hegel

<!-- badges: start -->
[![R-CMD-check](https://github.com/DyfanJones/hegel-r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/DyfanJones/hegel-r/actions/workflows/R-CMD-check.yaml)
[![R-universe version](https://DyfanJones.r-universe.dev/hegel/badges/version)](https://DyfanJones.r-universe.dev/hegel)
<!-- badges: end -->

Property-based testing for R, built on the [Hegel](https://hegel.dev) engine.

Instead of picking example inputs yourself, you state something that should hold
for *every* input. hegel looks for a counterexample and shrinks it to the
smallest one it can find. The generation and shrinking come from Hegel, a Rust
engine made by the developers of Python's Hypothesis.

> A community library, not an official Hegel project. It is experimental, and Hegel
> itself is in beta, so expect changes.

## Installation

From R-universe, which has ready-made builds for Windows and macOS:

```r
install.packages(
  "hegel",
  repos = c("https://dyfanjones.r-universe.dev", "https://cloud.r-project.org")
)
```

Or from GitHub. This needs [Rust](https://rustup.rs) 1.86 or later, and the first
build takes a minute or two:

```r
pak::pak("DyfanJones/hegel-r")
```

To build on Windows, also run `rustup target add x86_64-pc-windows-gnu`
(or `aarch64-pc-windows-gnullvm` for R on ARM64).

## Example

`my_sort()` looks fine, but it loses duplicates:

```r
library(testthat)
library(hegel)

my_sort <- function(x) sort(unique(x))

test_that("my_sort() matches sort()", {
  hegel_test(function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    expect_equal(my_sort(x), sort(x))
  })
})
#> x <- c(0L, 0L)
#> Expected `my_sort(x)` to equal `sort(x)`.
#> ...
#>
#> To reproduce this failure, add this argument to hegel_test():
#>     reproduce_failure = "AXicY2VgYGBkZOBiZEBhMAAAAd8AIQ=="
```

`tc` is the test case. `tc$draw()` gets a value from a generator, and the rest is
an ordinary test. Any error counts as a failure, so `expect_*()` and
`stopifnot()` both work.

## Guides

- [Get started](https://dyfanjones.github.io/hegel-r/articles/hegel.html)
- [Using hegel with testthat](https://dyfanjones.github.io/hegel-r/articles/testthat.html)
- [What to test](https://dyfanjones.github.io/hegel-r/articles/properties.html):
  patterns for finding rules
- [Making inputs](https://dyfanjones.github.io/hegel-r/articles/generators.html):
  vectors, data frames, nested values and your own
- [Testing a sequence of actions](https://dyfanjones.github.io/hegel-r/articles/stateful.html):
  for connections, caches and anything else that remembers
- [When a test fails](https://dyfanjones.github.io/hegel-r/articles/failures.html):
  reading, reproducing and fixing failures
- [Settings](https://dyfanjones.github.io/hegel-r/articles/settings.html): for one test, one
  run or a whole project with `hegel.toml`
- [Testing C, C++ and Rust code](https://dyfanjones.github.io/hegel-r/articles/compiled-code.html)
- [If you know Hegel or Hypothesis](https://dyfanjones.github.io/hegel-r/articles/hegel-users.html)

The [reference](https://dyfanjones.github.io/hegel-r/reference/) lists every generator.

## Data frames

Give `gs_data_frames()` a generator for each column:

```r
orders <- gs_data_frames(
  id    = gs_vectors(gs_integers(1, 1000), unique = TRUE),
  group = gs_factors(c("a", "b")),
  date  = gs_dates("2026-01-01", "2026-12-31"),
  value = gs_doubles(0, 100)
)

test_that("every group has a total", {
  hegel_test(function(tc) {
    df <- tc$draw(orders)
    totals <- tapply(df$value, df$group, sum)
    expect_false(anyNA(totals))
  })
})
#> df <- data.frame(
#>   id = integer(0),
#>   group = factor(character(0), levels = c("a", "b")),
#>   date = as.Date(character(0)),
#>   value = numeric(0)
#> )
#> Expected `anyNA(totals)` to be FALSE.
```

`tapply()` gives `NA` for a group with no rows, so this fails on an empty data
frame. Failures are written as R code that you can paste into the console.

## Repeatable runs

Inputs change on every run, except on CI and CRAN, where they are fixed. Use
`seed` or `derandomize` to choose. Settings can also come from `hegel.toml` or
`HEGEL_*` environment variables, as for every Hegel library.

See [DESIGN.md](https://github.com/DyfanJones/hegel-r/blob/main/DESIGN.md) for how it works and what is planned.

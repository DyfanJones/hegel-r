# hegel

<!-- badges: start -->
[![R-CMD-check](https://github.com/DyfanJones/hegel-r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/DyfanJones/hegel-r/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Property-based testing for R, built on the [Hegel](https://hegel.dev) engine.

Instead of picking example inputs yourself, you state something that should hold
for *every* input. hegel looks for a counterexample and shrinks it to the
smallest one it can find. The generation and shrinking come from Hegel, a Rust
engine made by the developers of Python's Hypothesis.

> Experimental, and not an official Hegel project. Hegel itself is in beta, so
> expect changes.

## Installation

You need [Rust](https://rustup.rs) 1.86 or later. The first build takes a minute
or two.

```r
pak::pak("DyfanJones/hegel-r")
```

On Windows, also run `rustup target add x86_64-pc-windows-gnu`.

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
`stopifnot()` both work. See `vignette("testthat", package = "hegel")` for more on
using the two together.

## If you know Hegel

The API follows Hegel's other frontends:

| Python | R |
|---|---|
| `@hegel.test` on a function of `tc` | `hegel_test(function(tc) ...)` |
| `gs.integers()`, `gs.text()`, ... | `gs_integers()`, `gs_text()`, ... |
| `tc.draw()`, `tc.assume()`, `tc.note()`, `tc.target()`, ... | `tc$draw()`, `tc$assume()`, `tc$note()`, `tc$target()`, ... |
| `gs.integers().map(f)` | `gs_integers() \|> gs_map(f)` |
| `hegel.test(test_cases=500)` | `hegel_test(..., test_cases = 500)` |
| `hegel.Settings(...)` | `hegel_settings(...)` |
| `@hegel.reproduce_failure("...")` | `reproduce_failure = "..."` |
| `@hegel.explicit_test_case(x=1)` | `explicit_test_cases = list(list(x = 1))` |

These differ, because R does:

| Python | R |
|---|---|
| `gs.floats()` | `gs_doubles()` |
| `gs.lists()` | `gs_vectors()` for atomic vectors, `gs_lists()` for lists |
| `gs.fixed_dicts({"a": ...})` | `gs_tuples(a = ...)`, which gives a named list |
| `temporal.instants()` | `gs_datetimes()`, which gives `POSIXct` |
| | `gs_factors()`, `gs_data_frames()`, and `allow_na = TRUE` for missing values |

## Generators

- Numbers and logicals: `gs_integers()`, `gs_doubles()`, `gs_booleans()`,
  `gs_weighted_booleans()`
- Strings and bytes: `gs_text()`, `gs_characters()`, `gs_from_regex()`,
  `gs_binary()`, `gs_emails()`, `gs_urls()`, `gs_domains()`,
  `gs_ip_addresses()`, `gs_uuids()`
- Factors, dates and times: `gs_factors()`, `gs_dates()`, `gs_datetimes()`
- Data frames: `gs_data_frames()`
- Collections: `gs_vectors()`, `gs_lists()`, `gs_tuples()`,
  `gs_permutations()`, `gs_subsequences()`, `gs_samples()`
- Choosing and combining: `gs_just()`, `gs_none()`, `gs_sampled_from()`,
  `gs_one_of()`, `gs_optional()`, `gs_map()`, `gs_filter()`, `gs_flat_map()`,
  `gs_composite()`, `gs_builds()`

`hegel_examples()` shows what a generator makes.

For packages with C, C++ or Rust code, `gs_text(encodings = c("UTF-8", "latin1"))`
checks that text is handled correctly in both.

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

## Decorator syntax

With [adorn](https://github.com/DyfanJones/adorn), you can write tests in the
style of `@hegel.test`:

```r
library(adorn)

matches_sort <- as_hegel_test(test_cases = 500) %@% function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  expect_equal(my_sort(x), sort(x))
}

test_that("my_sort() matches sort()", {
  matches_sort()
})
```

## Repeatable runs

Inputs change on every run, except on CI and CRAN, where they are fixed. Use
`seed` or `derandomize` to choose. Settings can also come from `hegel.toml` or
`HEGEL_*` environment variables, as for every Hegel library.

See [DESIGN.md](DESIGN.md) for how it works and what is planned.

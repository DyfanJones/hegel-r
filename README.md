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
library(hegel)
library(testthat)

my_sort <- function(x) sort(unique(x))

test_that("my_sort() keeps every element", {
  check_property(
    function(x) expect_length(my_sort(x), length(x)),
    x = gen_integer(len = c(0, 50))
  )
})
#> Property failed. Smallest failing input found:
#>   x = c(0L, 0L)
#> Error:
#>   Expected `my_sort(x)` to have length 2.
#>   Actual length: 1.
#> Replay it with `.reproduce = "..."`.
```

Any error counts as a failure, so `expect_*()` and `stopifnot()` both work.

## Generators

| Generator | Makes |
|---|---|
| `gen_integer()`, `gen_double()`, `gen_logical()`, `gen_character()` | Vectors. `len` sets the length and `na = TRUE` adds missing values |
| `gen_constant()`, `gen_element()`, `gen_one_of()` | A fixed value, an element of a vector, or a value from one of several generators |
| `gen_list()` | A list of varying length, or a named record |
| `gen_map()`, `gen_compose()` | Transformed values, or values built in steps |

Use `gen_sample()` to see what a generator makes, and `assume()` to discard
inputs that don't apply.

## Decorator syntax

With [adorn](https://github.com/DyfanJones/adorn) you can attach generators to
the property itself:

```r
library(adorn)

keeps_length <- given(x = gen_integer(len = c(0, 50))) %@%
  function(x) expect_length(my_sort(x), length(x))

test_that("my_sort() keeps every element", {
  keeps_length()
})
```

## Repeatable runs

Inputs change on every run, except on CI and CRAN, where they are fixed. Use
`.seed` for a fixed set of inputs, or `.reproduce` to replay one failure.

See [DESIGN.md](DESIGN.md) for how it works and what is planned.

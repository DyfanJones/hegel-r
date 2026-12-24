# Get started

Most tests check examples: `expect_equal(add(1, 2), 3)`. They only find
the bugs you thought to look for.

A property-based test states a rule that should hold for *every* input.
hegel makes up inputs, looks for one that breaks the rule, and shrinks
it to the simplest one it can find.

## Your first property

This function should limit each value to a range:

``` r

library(hegel)

clamp <- function(x, low, high) {
  ifelse(x < low, low, ifelse(x > high, high, x))
}

clamp(c(-5, 3, 50), 0, 10)
```

    ## [1]  0  3 10

It works on that example. Here is a rule for any input: the result is as
long as `x`, and never outside the range.

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  y <- clamp(x, 0, 10)
  stopifnot(length(y) == length(x), y >= 0, y <= 10)
})
```

Nothing is printed, so the rule held for all 100 inputs. There are three
parts:

- **`tc`** is the test case: one attempt at running your function.
- **`gs_vectors(gs_integers())`** is a generator, which describes the
  values to try. All generators start with `gs_`.
- **`tc$draw()`** gets a value from a generator.

The rest is ordinary R. If the function gives an error, the rule is
broken.

## When a rule is broken

R has missing values, so allow them too:

``` r

try(outFile = stdout(), hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(allow_na = TRUE)))
  y <- clamp(x, 0, 10)
  stopifnot(length(y) == length(x), y >= 0, y <= 10)
}))
```

    ## Error in test_fn(tc) : x <- NA_integer_
    ## y >= 0 is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAQAAAABAQAKAQAAAAABAQEA"

([`try()`](https://rdrr.io/r/base/try.html) is only there so that this
page can be built.)

The first line is the input that broke the rule. hegel probably found it
in a longer vector, then removed everything that didn’t matter.

Here the function is fine and the rule was wrong: `NA` should stay `NA`.
That is common, and useful. You now know what `clamp()` does with
missing values, and can say so:

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(allow_na = TRUE)))
  y <- clamp(x, 0, 10)
  stopifnot(identical(is.na(y), is.na(x)))
  stopifnot(all(y >= 0 & y <= 10, na.rm = TRUE))
})
```

## Several inputs

Draw as many values as you need. Later draws can use earlier ones, so
this range is always the right way round:

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  low <- tc$draw(gs_integers(-100, 100))
  high <- tc$draw(gs_integers(low, 100))
  once <- clamp(x, low, high)
  stopifnot(identical(clamp(once, low, high), once))
})
```

## See what a generator makes

``` r

hegel_examples(gs_vectors(gs_integers(0, 9), max_size = 4), 4)
```

    ## [[1]]
    ## integer(0)
    ## 
    ## [[2]]
    ## integer(0)
    ## 
    ## [[3]]
    ## [1] 6 0
    ## 
    ## [[4]]
    ## [1] 9 3

## In your package’s tests

Put
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
inside
[`test_that()`](https://testthat.r-lib.org/reference/test_that.html),
and use any expectation you like:

``` r

test_that("clamp() keeps the length", {
  hegel_test(function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    expect_length(clamp(x, 0, 10), length(x))
  })
})
```

[`vignette("testthat", package = "hegel")`](https://dyfanjones.github.io/hegel-r/articles/testthat.md)
covers this in more detail. There are more guides on the
[website](https://dyfanjones.github.io/hegel-r/articles/).

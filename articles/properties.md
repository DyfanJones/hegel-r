# What to test

The hard part of property-based testing is thinking of a rule. You can’t
write the expected answer, because you don’t know the input. These
patterns cover most cases.

``` r

library(hegel)
```

## There and back again

If one function undoes another, you should get back what you started
with. This suits readers and writers, encoders and decoders, and
conversions.

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_text(max_size = 5), min_size = 1))
  file <- tempfile()
  on.exit(unlink(file))
  write.csv(data.frame(x = x), file, row.names = FALSE)
  stopifnot(identical(read.csv(file)$x, x))
})
```

    ## Error in `test_fn()`:
    ## ! x <- ""
    ## identical(read.csv(file)$x, x) is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAMAAAABAQQAAAAAAQA="

An empty string in a CSV file comes back as a missing value. Rules like
this find a lot of bugs for little effort, so look for one first.

## Same answer, another way

Compare your function with something slower, simpler or already trusted.
This is ideal when you rewrite R code in C or Rust.

``` r

fast_cumsum <- function(x) Reduce(`+`, x, accumulate = TRUE)

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(-1000, 1000), min_size = 1))
  stopifnot(identical(fast_cumsum(x), cumsum(x)))
})
```

## Something never changes

Sorting keeps the same values. Filtering never adds rows. Cleaning keeps
the column names.

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers()))
  y <- sort(x)
  stopifnot(length(y) == length(x), !is.unsorted(y), setequal(x, y))
})
```

## Twice is the same as once

Cleaning, formatting and rounding should have nothing left to do the
second time.

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_text())
  once <- trimws(x)
  stopifnot(identical(trimws(once), once))
})
```

## Change the input, and predict the change

You may not know the answer, but you often know how it should move.
Shuffling shouldn’t change a maximum. Doubling every value doubles the
total.

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(), min_size = 1))
  shuffled <- tc$draw(gs_permutations(x))
  stopifnot(max(shuffled) == max(x))
})
```

## It doesn’t fall over

The weakest rule is still useful: any input gives a result or a clear
error, and never crashes. Use it for parsers and anything that reads
files from other people.

``` r

parse_number <- function(x) {
  value <- suppressWarnings(as.numeric(x))
  if (is.na(value)) stop("`x` is not a number.") else value
}

hegel_test(function(tc) {
  x <- tc$draw(gs_text())
  result <- tryCatch(parse_number(x), error = conditionMessage)
  stopifnot(is.numeric(result) || result == "`x` is not a number.")
})
```

[`gs_anything()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md)
goes further, and tries any R data. This function should always say
`TRUE` or `FALSE`:

``` r

is_blank <- function(x) {
  if (is.null(x) || x == "") TRUE else FALSE
}

hegel_test(function(tc) {
  x <- tc$draw(gs_anything())
  stopifnot(is_blank(x) %in% c(TRUE, FALSE))
})
```

    ## Error in `if (is.null(x) || x == "") ...`:
    ## ! x <- list()
    ## missing value where TRUE/FALSE needed
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAIAAAAACgEAAAAEAQA="

It is a good test for functions that check their input. For functions
that need a certain kind of input, the rule is usually that anything
else gives your own error message, and not a confusing one from R.

## Tips

- **Don’t write your function again in the test.** It will have the same
  bugs. Check something simpler about the result.
- **Start with wide inputs.** Add limits only where your function has
  them. Empty vectors and `NA` find many bugs.
- **Keep your example tests.** They show what the function is for.
  Properties cover the cases you didn’t think of.

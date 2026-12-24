# Testing C, C++ and Rust code

``` r

library(hegel)
```

Compiled code gets R’s values without R’s safety checks, so unusual
inputs cause wrong answers and crashes instead of errors. Property-based
tests suit it well. Here are the inputs that cause the most trouble.

## Text that isn’t UTF-8

R can store text in several encodings. Rust, and many C libraries,
assume it is all UTF-8. This function does what such code often does: it
takes the bytes and calls them UTF-8.

``` r

native_copy <- function(x) {
  result <- rawToChar(charToRaw(x))
  Encoding(result) <- "UTF-8"
  result
}
```

An ordinary test with `"café"` passes, as text you type is usually
UTF-8. Ask for Latin-1 too, and the rule is that the encoding makes no
difference:

``` r

same_in_any_encoding <- function(f) {
  hegel_test(function(tc) {
    x <- tc$draw(gs_text(encodings = c("UTF-8", "latin1")))
    stopifnot(identical(f(x), f(enc2utf8(x))))
  })
}

same_in_any_encoding(native_copy)
```

    ## Error in `test_fn()`:
    ## ! x <- iconv("\u00a0", "UTF-8", "latin1")
    ## identical(f(x), f(enc2utf8(x))) is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAIAAAABAQQBAAAAoAAAAA=="

The fix is to convert text in R before the call:

``` r

same_in_any_encoding(function(x) native_copy(enc2utf8(x)))
```

Remember names, factor levels and text inside lists. They need it as
well.

## Characters and bytes

One character can take up to four bytes. Code that cuts or reverses
bytes breaks text:

``` r

first_bytes <- function(x, n) {
  bytes <- charToRaw(x)
  rawToChar(bytes[seq_len(min(n, length(bytes)))])
}

hegel_test(function(tc) {
  x <- tc$draw(gs_text())
  n <- tc$draw(gs_integers(0, 10))
  stopifnot(validUTF8(first_bytes(x, n)))
})
```

    ## Error in `test_fn()`:
    ## ! x <- "0\u0080"
    ## n <- 2L
    ## validUTF8(first_bytes(x, n)) is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_test():
    ##     reproduce_failure = "AAIAAAAEAgAAADAAAACAAAAAAAoBAAAAAg=="

## Missing values

In C, `NA_integer_` is just the smallest integer, so sums and
comparisons give nonsense. `NA` in a string is easy to mistake for the
text `"NA"`. Add `allow_na = TRUE`, and compare with R:

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_integers(allow_na = TRUE)))
  expect_identical(my_max(x), if (length(x)) max(x) else NA_integer_)
})
```

## Other inputs worth trying

- **Empty vectors.**
  [`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  makes them unless you set `min_size`.
- **Very large and very small numbers.** Unlimited
  [`gs_integers()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  and
  [`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  include them, along with `NaN` and infinity for doubles.
- **Raw bytes.**
  [`gs_binary()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  suits parsers and file formats.

## Rewriting R code

Keep the R version in your tests, and check that both give the same
answer:

``` r

hegel_test(function(tc) {
  x <- tc$draw(gs_vectors(gs_doubles(allow_na = TRUE)))
  expect_equal(fast_version(x), slow_version(x))
})
```

## If R crashes

A crash ends the R session, so hegel can’t shrink the input or show it
to you. Print each input before it is used, and fix the seed:

``` r

hegel_test(
  function(tc) {
    x <- tc$draw(gs_text())
    message(deparse(x))
    my_function(x)
  },
  seed = 1
)
```

The last line printed is the input that crashed. Then run your function
on it with a debugger, or `R -d valgrind`.

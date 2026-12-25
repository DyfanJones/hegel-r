# Any R data

`gs_anything()` is for checking that a function copes with whatever it
is given. Use it when the rule is that bad input gives a clear error, or
`FALSE`, instead of a confusing error or a wrong answer.

## Usage

``` r
gs_anything()

gs_any_vector(min_size = 0, max_size = 10, allow_na = TRUE)

gs_any_list(min_size = 0, max_size = 4, allow_na = TRUE)

gs_any_data_frame(min_rows = 0, max_rows = 5, allow_na = TRUE, nested = FALSE)
```

## Arguments

- min_size, max_size, min_rows, max_rows:

  Shortest and longest length, or fewest and most rows.

- allow_na:

  If `TRUE`, values can be `NA`.

- nested:

  If `TRUE`, a column can be a matrix or another data frame, as in what
  [`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
  returns.

## Value

A generator.

## Details

`gs_any_vector()`, `gs_any_list()` and `gs_any_data_frame()` are for a
function that takes one of those, but doesn't mind what is in it.

`gs_anything()` makes `NULL`, vectors of every type, matrices, factors,
dates, date-times, durations, lists, data frames and functions. They
include the values that most often cause trouble: empty vectors, `NA`,
`NaN`, infinity, names that are missing or repeated, text that isn't
UTF-8, and data frames that have no rows or columns, or that have a
matrix or another data frame as a column. Failures shrink towards
`NULL`, then towards short vectors.

If your function only takes numbers, say,
`gs_vectors(gs_doubles(allow_na = TRUE))` will test it more thoroughly.

## Examples

``` r
str(hegel_examples(gs_anything(), 5))
#> List of 5
#>  $ : NULL
#>  $ : Named logi FALSE
#>   ..- attr(*, "names")= chr ""
#>  $ : chr [1:10] "DxDDxDDDDD" "1/0" "áá" "¥¥¥¥¥¥" ...
#>  $ :List of 2
#>   ..$ bc:List of 2
#>   .. ..$ :'data.frame':  5 obs. of  1 variable:
#>   .. .. ..$ a: logi [1:5, 1:2] FALSE FALSE TRUE TRUE TRUE FALSE ...
#>   .. ..$ : NULL
#>   ..$   : list()
#>  $ : num [1:3, 1:3] 1.00 4.73 1.00e+09 -1.51e+308 1.00 ...
str(hegel_examples(gs_any_vector(), 3))
#> List of 3
#>  $ : logi(0) 
#>  $ : num(0) 
#>  $ : num [1:10] 1.52e+288 1.09e+308 -5.76e+163 6.40e-242 1.98e+223 ...

# A bug: this gives an error for an empty vector, and for NA
is_blank <- function(x) if (is.null(x) || x == "") TRUE else FALSE
try(hegel_test(function(tc) {
  x <- tc$draw(gs_anything())
  stopifnot(is_blank(x) %in% c(TRUE, FALSE))
}))
#> Error in if (is.null(x) || x == "") TRUE else FALSE : x <- list()
#> missing value where TRUE/FALSE needed
#> 
#> To reproduce this failure, add this argument to hegel_test():
#>     reproduce_failure = "AAIAAAAACgEAAAAEAQA="
```

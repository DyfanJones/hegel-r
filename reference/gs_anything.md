# Any R data

For checking that a function copes with whatever it is given. Use it
when the rule is that bad input gives a clear error, or `FALSE`, instead
of a confusing error or a wrong answer.

## Usage

``` r
gs_anything()
```

## Value

A generator.

## Details

It makes `NULL`, vectors of every type, matrices, factors, dates,
date-times, lists, data frames and functions. They include the values
that most often cause trouble: empty vectors, `NA`, `NaN`, infinity,
names that are missing or repeated, and data frames with no rows or
columns. Failures shrink towards `NULL`, then towards short vectors.

If your function only takes numbers, say,
`gs_vectors(gs_doubles(allow_na = TRUE))` will test it more thoroughly.

## Examples

``` r
str(hegel_examples(gs_anything(), 5))
#> List of 5
#>  $ : NULL
#>  $ : Named logi FALSE
#>   ..- attr(*, "names")= chr ""
#>  $ : Named chr [1:10] "Scunthorpe" "\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}\U{0c2d3d}" "¸\U{08012f}¸@ \U{08012f}¸\U{08012f}\U{08012f} " "" ...
#>   ..- attr(*, "names")= chr [1:10] "bb" "cc" "cc" "a" ...
#>  $ :List of 4
#>   ..$ :List of 4
#>   .. ..$ :'data.frame':  1 obs. of  3 variables:
#>   .. .. ..$ a: Date[1:1], format: "8973-09-18"
#>   .. .. ..$ b: logi TRUE
#>   .. .. ..$ c: Date[1:1], format: "2055-11-01"
#>   .. ..$ : Named num [1:8] NA NA 4.46e-37 -1.11e+308 1.68e-16 ...
#>   .. .. ..- attr(*, "names")= chr [1:8] "" "cc" "cb" "ac" ...
#>   .. ..$ : Date[1:10], format: "2000-04-19" "1999-05-17" ...
#>   .. ..$ :'data.frame':  3 obs. of  0 variables
#>   ..$ :'data.frame': 2 obs. of  2 variables:
#>   .. ..$ a: Factor w/ 3 levels "a","b","c": 1 3
#>   .. ..$ b: Date[1:2], format: "2005-06-10" "2001-06-29"
#>   ..$ :List of 3
#>   .. ..$ : int [1:8] 4146 294 NA 616 1458403017 -136 31100 -8327
#>   .. ..$ :'data.frame':  3 obs. of  2 variables:
#>   .. .. ..$ a: chr [1:3] NA "\003\u009a\u009aåå\u009a9Ä\003å" "INF"
#>   .. .. ..$ b: num [1:3] -1.70e-227 1.54e+308 -1.32e-21
#>   .. ..$ :'data.frame':  2 obs. of  0 variables
#>   ..$ : chr [1:2, 1:2] "Ý\036\036Ý\036\036\036ÝÝÝ" "\U{08495f}" "กา" "if"
#>  $ : num [1:3, 1:3] 1.00 4.73 1.00e+09 -1.51e+308 1.00 ...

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

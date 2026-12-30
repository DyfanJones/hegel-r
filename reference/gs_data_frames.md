# Data frames

Give a generator for each column. Rows are generated one at a time, so
failures shrink to the few rows that matter. Unless you set `min_rows`,
some data frames have no rows, as these often cause bugs.

## Usage

``` r
gs_data_frames(..., min_rows = 0, max_rows = NULL)
```

## Arguments

- ...:

  Named generators, one for each column. Each makes one value, for one
  row. For a column without repeats, such as an ID, use
  `gs_vectors(..., unique = TRUE)`, or `unique_by`, and leave its size
  to the data frame. For a list column, use
  [`gs_lists()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  in the same way. It takes a generator for what goes in each row.

- min_rows, max_rows:

  Fewest and most rows. `NULL` leaves the maximum to the engine.

## Value

A generator of base data frames. For a tibble or data.table, convert it
with
[`gs_map()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md).

## Examples

``` r
orders <- gs_data_frames(
  id = gs_vectors(gs_integers(1, 1000), unique = TRUE),
  group = gs_factors(c("a", "b")),
  date = gs_dates("2026-01-01", "2026-12-31"),
  value = gs_doubles(0, 100, allow_na = TRUE),
  max_rows = 5
)
hegel_examples(orders, 2)
#> [[1]]
#> [1] id    group date  value
#> <0 rows> (or 0-length row.names)
#> 
#> [[2]]
#> [1] id    group date  value
#> <0 rows> (or 0-length row.names)
#> 

# Each row of `tags` has a character vector
tags <- gs_lists(gs_vectors(gs_sampled_from(c("new", "sale")), max_size = 2))
posts <- gs_data_frames(id = gs_integers(1, 9), tags = tags, max_rows = 3)
str(hegel_examples(posts, 2))
#> List of 2
#>  $ :'data.frame':    0 obs. of  2 variables:
#>   ..$ id  : int(0) 
#>   ..$ tags: list()
#>  $ :'data.frame':    0 obs. of  2 variables:
#>   ..$ id  : int(0) 
#>   ..$ tags: list()

# A bug: the total is NA if any value is missing
try(hegel_test(function(tc) {
  df <- tc$draw(orders)
  stopifnot(!is.na(sum(df$value)))
}))
#> Error in test_fn(tc) : df <- data.frame(
#>   id = 1L,
#>   group = factor("a", levels = c("a", "b")),
#>   date = as.Date("2026-01-01"),
#>   value = NA_real_
#> )
#> !is.na(sum(df$value)) is not TRUE
#> 
#> To reproduce this failure, add this argument to hegel_test():
#>     reproduce_failure = "AXicY2dgYGBkZOBiBNEoFAMTAxQwAhUAAAUyADI="
```

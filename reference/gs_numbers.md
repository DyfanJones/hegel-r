# Numbers and logical values

Each generator makes a single value. Use
[`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
for longer vectors.

## Usage

``` r
gs_integers(min_value = NULL, max_value = NULL, allow_na = FALSE)

gs_doubles(
  min_value = NULL,
  max_value = NULL,
  allow_nan = NULL,
  allow_infinity = NULL,
  allow_subnormal = TRUE,
  min_value_exclusive = NULL,
  max_value_exclusive = NULL,
  allow_na = FALSE
)

gs_booleans(allow_na = FALSE)

gs_weighted_booleans(p, allow_na = FALSE)
```

## Arguments

- min_value, max_value:

  Smallest and largest value. `NULL` means no limit, apart from the
  range of the type.

- allow_na:

  If `TRUE`, `NA` can be generated.

- allow_nan, allow_infinity:

  Whether to generate `NaN` and infinite values. By default, `NaN` is
  allowed when there are no limits, and each infinity when there is no
  limit in its direction.

- allow_subnormal:

  Whether to generate numbers so close to zero that they lose precision.

- min_value_exclusive, max_value_exclusive:

  Limits that can't themselves be generated. Use these instead of
  `min_value` and `max_value`.

- p:

  Probability of `TRUE`.

## Value

A generator.

## Details

`allow_na` is specific to R. When it is `TRUE`, some values are `NA`.
Failures only shrink to `NA` when an ordinary value wouldn't fail.

## Examples

``` r
hegel_examples(gs_integers(1, 6), 3)
#> [[1]]
#> [1] 1
#> 
#> [[2]]
#> [1] 2
#> 
#> [[3]]
#> [1] 2
#> 
hegel_examples(gs_doubles(0, 1), 3)
#> [[1]]
#> [1] 0
#> 
#> [[2]]
#> [1] 0.5675327
#> 
#> [[3]]
#> [1] 0.681667
#> 
hegel_examples(gs_booleans(allow_na = TRUE), 3)
#> [[1]]
#> [1] FALSE
#> 
#> [[2]]
#> [1] TRUE
#> 
#> [[3]]
#> [1] FALSE
#> 
```

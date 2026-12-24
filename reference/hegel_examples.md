# See what a generator makes

For trying generators out. Don't use it to get data for a test, as it
can't be shrunk.

## Usage

``` r
hegel_examples(generator, n = 10, seed = NULL)
```

## Arguments

- generator:

  A generator.

- n:

  Number of values.

- seed:

  A whole number for the same values each time.

## Value

A list of up to `n` values. There can be fewer if the generator has few
possible values, or rejects many.

## Examples

``` r
hegel_examples(gs_integers(1, 100), 5)
#> [[1]]
#> [1] 1
#> 
#> [[2]]
#> [1] 28
#> 
#> [[3]]
#> [1] 28
#> 
#> [[4]]
#> [1] 61
#> 
#> [[5]]
#> [1] 50
#> 
```

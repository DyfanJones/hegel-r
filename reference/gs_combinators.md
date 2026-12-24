# Choose and combine generators

- `gs_just()` always gives `value`, and `gs_none()` always gives `NULL`.

- `gs_sampled_from()` picks one of `elements`.

- `gs_one_of()` picks one of several generators.

- `gs_optional()` gives `NULL` or a value.

- `gs_map()` changes each value with a function.

- `gs_filter()` keeps values for which `predicate` is `TRUE`. If that is
  rare, build valid values directly instead.

- `gs_flat_map()` uses each value to make another generator, and draws
  from it.

- `gs_composite()` builds a value with several draws. It is the most
  flexible: later draws can depend on earlier ones.

- `gs_builds()` calls a function with generated arguments.

## Usage

``` r
gs_just(value)

gs_none()

gs_sampled_from(elements)

gs_one_of(...)

gs_optional(generator)

gs_map(generator, f)

gs_filter(generator, predicate)

gs_flat_map(generator, f)

gs_composite(fn)

gs_builds(target, ...)
```

## Arguments

- value:

  Any R object.

- elements:

  A vector or list that isn't empty.

- ...:

  Generators.

- generator:

  A generator.

- f:

  A function of the generated value. For `gs_flat_map()` it returns a
  generator.

- predicate:

  A function that returns `TRUE` or `FALSE`.

- fn:

  A function that takes a [test
  case](https://dyfanjones.github.io/hegel-r/reference/test_case.md),
  draws from it, and returns a value.

- target:

  A function to call.

## Value

A generator.

## Details

Failures shrink towards the first element or generator, and towards
`NULL` for `gs_optional()`.

## Examples

``` r
hegel_examples(gs_sampled_from(c("a", "b", "c")), 3)
#> [[1]]
#> [1] "a"
#> 
#> [[2]]
#> [1] "a"
#> 
#> [[3]]
#> [1] "a"
#> 
hegel_examples(gs_integers(1, 9) |> gs_map(\(x) x * 10L), 3)
#> [[1]]
#> [1] 10
#> 
#> [[2]]
#> [1] 30
#> 
#> [[3]]
#> [1] 30
#> 

# A range: the second draw depends on the first
ranges <- gs_composite(function(tc) {
  from <- tc$draw(gs_integers(0, 100))
  c(from = from, to = tc$draw(gs_integers(from, 100)))
})
hegel_examples(ranges, 2)
#> [[1]]
#> from   to 
#>    0    0 
#> 
#> [[2]]
#> from   to 
#>   28   32 
#> 
```

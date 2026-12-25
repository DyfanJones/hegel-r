# Vectors, lists and samples

- `gs_vectors()` makes an atomic vector, by joining single values.

- `gs_lists()` makes a list, whose elements can be anything.

- `gs_tuples()` makes a list with one element from each generator. Name
  the generators to get a named list.

- `gs_permutations()` puts `elements` in a random order.

- `gs_subsequences()` picks some of `elements` and keeps them in order.

- `gs_samples()` picks from `elements` in any order.

## Usage

``` r
gs_vectors(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  ptype = NULL,
  unique_by = NULL
)

gs_lists(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  unique_by = NULL
)

gs_tuples(...)

gs_permutations(elements)

gs_subsequences(elements, min_size = 0, max_size = NULL)

gs_samples(elements, min_size = 0, max_size = NULL, replacement = TRUE)
```

## Arguments

- elements:

  For `gs_vectors()` and `gs_lists()`, a generator for the elements. For
  the others, a vector or list to pick from.

- min_size, max_size:

  Shortest and longest length. `NULL` leaves the maximum to the engine.

- unique:

  If `TRUE`, all elements are different.

- ptype:

  An empty vector of the right type, such as
  [`character()`](https://rdrr.io/r/base/character.html). Only needed
  when `gs_vectors()` can't tell what an empty vector should be.

- unique_by:

  A function that gives the part of an element that must be different,
  such as `function(x) x$id`.

- ...:

  Generators.

- replacement:

  If `TRUE`, an element can be picked more than once.

## Value

A generator.

## Examples

``` r
hegel_examples(gs_vectors(gs_integers(0, 9), max_size = 5), 3)
#> [[1]]
#> integer(0)
#> 
#> [[2]]
#> integer(0)
#> 
#> [[3]]
#> [1] 6 0
#> 
hegel_examples(gs_tuples(id = gs_integers(1, 9), ok = gs_booleans()), 2)
#> [[1]]
#> [[1]]$id
#> [1] 1
#> 
#> [[1]]$ok
#> [1] FALSE
#> 
#> 
#> [[2]]
#> [[2]]$id
#> [1] 3
#> 
#> [[2]]$ok
#> [1] FALSE
#> 
#> 
hegel_examples(gs_permutations(1:5), 2)
#> [[1]]
#> [1] 1 2 3 4 5
#> 
#> [[2]]
#> [1] 2 1 5 4 3
#> 

# Users can share a name, but not an ID
user <- gs_tuples(id = gs_integers(1, 9), name = gs_sampled_from(c("a", "b")))
users <- gs_lists(user, max_size = 3, unique_by = \(x) x$id)
str(hegel_examples(users, 2))
#> List of 2
#>  $ : list()
#>  $ : list()
```

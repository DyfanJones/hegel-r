# Nested values

For values that contain more of the same, such as JSON, trees, or
folders inside folders. You give the simplest values, and a function
that puts smaller values together. Hegel decides how deep to go, and
keeps the total size under control.

## Usage

``` r
gs_recursive(leaf, branch, max_depth = 32, max_leaves = 100)
```

## Arguments

- leaf:

  A generator for the simplest values, which have nothing inside them.

- branch:

  A function that takes a generator of smaller values, and returns a
  generator that puts some of them together.

- max_depth:

  The most levels of nesting.

- max_leaves:

  The most leaves in one value.

## Value

A generator.

## Details

Failures shrink towards a single leaf.

A test takes up to a second with the default `max_leaves`, as values
that grow too big are thrown away and started again. For a faster test,
lower it.

## Examples

``` r
json <- gs_recursive(
  gs_one_of(gs_integers(), gs_text(max_size = 5)),
  function(children) gs_lists(children)
)
str(hegel_examples(json, 3))
#> List of 3
#>  $ : int 0
#>  $ : list()
#>  $ :List of 5
#>   ..$ : int -17171
#>   ..$ : int -43119252
#>   ..$ : int 52735
#>   ..$ : chr "􎍝"
#>   ..$ : int 1129587

# Sums, such as (1 + (2 + 3))
sums <- gs_recursive(
  gs_integers(0, 9) |> gs_map(as.character),
  function(children) {
    gs_tuples(children, children) |> gs_map(\(x) sprintf("(%s + %s)", x[[1]], x[[2]]))
  },
  max_leaves = 5
)
unlist(hegel_examples(sums, 5))
#> [1] "0"       "6"       "(5 + 1)" "0"       "8"      
```

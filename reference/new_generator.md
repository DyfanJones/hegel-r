# Make your own kind of generator

A generator is an S3 object: a list of fields that say what to draw,
with a class of its own on top of `hegel_generator`. The `do_draw()`
method for that class does the drawing.

## Usage

``` r
new_generator(class, ..., name = class, ptype = NULL)

do_draw(generator, tc)
```

## Arguments

- class:

  Name of the class.

- ...:

  Named fields.

- name:

  Short name, used to print the generator and to help the shrinker tell
  generators apart.

- ptype:

  If it makes vectors, an empty vector of the same type. This lets
  [`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  make empty vectors.

- generator:

  A generator.

- tc:

  A [test
  case](https://dyfanjones.github.io/hegel-r/reference/test_case.md).
  Use `tc$draw()` to draw from other generators. Those draws aren't
  shown on their own, as they are part of the value you return.

## Value

`new_generator()` returns a generator. `do_draw()` returns a value.

## Details

Most of the time you don't need this.
[`gs_composite()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
turns a function into a generator in one step. Write a class when you
want something with named options that you, or others, can look at and
reuse.

In a package, register the method with `@export` (roxygen2) or
`S3method()` in `NAMESPACE`. In a test file, use
[`registerS3method()`](https://rdrr.io/r/base/ns-internal.html), as R
doesn't look for methods there.

## Examples

``` r
gs_dice <- function(n, sides = 6) {
  new_generator("dice", n = n, sides = sides, ptype = integer())
}
do_draw.dice <- function(generator, tc) {
  rolls <- gs_integers(1, generator$sides)
  sum(tc$draw(gs_vectors(rolls, generator$n, generator$n)))
}
registerS3method("do_draw", "dice", do_draw.dice)

hegel_examples(gs_dice(2), 3)
#> [[1]]
#> [1] 2
#> 
#> [[2]]
#> [1] 3
#> 
#> [[3]]
#> [1] 5
#> 
```

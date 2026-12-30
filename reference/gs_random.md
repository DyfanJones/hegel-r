# Random numbers

R's own random numbers, such as those from
[`rnorm()`](https://rdrr.io/r/stats/Normal.html) or
[`sample()`](https://rdrr.io/r/base/sample.html), are the same in every
test case. That way a failure can be repeated and shrunk, but on their
own they only test one set of numbers. There are two ways to vary them:

## Usage

``` r
gs_seeds()

gs_normal(mean = 0, sd = 1)

gs_gamma(shape, rate = 1)

gs_beta(shape1, shape2)
```

## Arguments

- mean, sd:

  Mean and standard deviation.

- shape, rate:

  Shape and rate of the gamma distribution. The mean is `shape / rate`.

- shape1, shape2:

  The two shapes of the beta distribution.

## Value

A generator. `gs_seeds()` makes whole numbers for
[`set.seed()`](https://rdrr.io/r/base/Random.html), and the others make
doubles.

## Details

- If the code you are testing uses random numbers, start the test with
  `set.seed(tc$draw(gs_seeds()))`. Each test case then gets different
  ones, and a failure still repeats exactly.

- If the test needs realistic numbers, draw them. `gs_normal()`,
  `gs_gamma()` and `gs_beta()` are like
  [`rnorm()`](https://rdrr.io/r/stats/Normal.html),
  [`rgamma()`](https://rdrr.io/r/stats/GammaDist.html) and
  [`rbeta()`](https://rdrr.io/r/stats/Beta.html), and can be shrunk.

Hegel often uses a value again on purpose, as repeats find bugs, and the
most extreme values are left out. So to check a statistic, such as the
mean of a sample, use a seed and
[`rnorm()`](https://rdrr.io/r/stats/Normal.html).

Unlike
[`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md),
these distributions rarely give extreme values, and never `NaN` or
infinity. So use
[`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
to look for bugs in general.

Failures shrink towards `mean` for `gs_normal()`, and towards 0 for the
others.

## Examples

``` r
# The code being tested uses random numbers
hegel_test(function(tc) {
  set.seed(tc$draw(gs_seeds()))
  x <- sample(10)
  stopifnot(identical(sort(x), 1:10))
})

hegel_examples(gs_normal(mean = 100, sd = 15), 3)
#> [[1]]
#> [1] 100
#> 
#> [[2]]
#> [1] 95.22041
#> 
#> [[3]]
#> [1] 94.67897
#> 
hegel_examples(gs_vectors(gs_beta(2, 5), 3, 3), 2)
#> [[1]]
#> [1] 2.785871e-06 2.785871e-06 2.785871e-06
#> 
#> [[2]]
#> [1] 0.16116292 0.30649490 0.09027539
#> 
```

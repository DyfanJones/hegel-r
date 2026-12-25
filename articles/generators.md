# Making inputs

``` r

library(hegel)
```

A generator describes values to try. This guide shows how to build the
inputs your function needs. The
[reference](https://dyfanjones.github.io/hegel-r/reference/index.md)
lists every generator.

## Pick a generator

| You need | Use |
|----|----|
| One number, string or `TRUE`/`FALSE` | [`gs_integers()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md), [`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md), [`gs_text()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md), [`gs_booleans()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md) |
| A vector | `gs_vectors(gs_integers())` |
| A list | `gs_lists(gs_text())`, or `gs_tuples(a = ..., b = ...)` for fixed elements |
| One of a few choices | `gs_sampled_from(c("left", "right"))` |
| Dates, times and factors | [`gs_dates()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), [`gs_datetimes()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), [`gs_factors()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md) |
| Times of day, and lengths of time | [`gs_times()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), [`gs_durations()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md) |
| A data frame | `gs_data_frames(id = ..., value = ...)` |
| Text in a certain format | `gs_from_regex("[A-Z]{2}[0-9]{4}")`, [`gs_emails()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md), [`gs_urls()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md) |
| Text that follows a grammar | [`gs_from_lark()`](https://dyfanjones.github.io/hegel-r/reference/gs_from_lark.md) |
| A value or `NULL` | `gs_optional(gs_integers())` |
| Any vector, list or data frame | [`gs_any_vector()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md), [`gs_any_list()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md), [`gs_any_data_frame()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md) |
| Any R data at all | [`gs_anything()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md) |

Generators for single values take `allow_na = TRUE` to include missing
values.

## Change values

[`gs_map()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
puts each value through a function:

``` r

even <- gs_integers(0, 50) |> gs_map(\(x) x * 2L)
unlist(hegel_examples(even, 5))
```

    ## [1]  0 28 28 60 50

[`gs_filter()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
keeps the values that pass a test. Use it when most of them do. If few
pass, the run is slow or stops with an error, so build valid values
directly, as above.

``` r

not_zero <- gs_integers(-5, 5) |> gs_filter(\(x) x != 0)
unlist(hegel_examples(not_zero, 5))
```

    ## [1] -2 -2  1  3  2

## Values that depend on each other

[`gs_composite()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
turns a function with several draws into one generator:

``` r

date_ranges <- gs_composite(function(tc) {
  start <- tc$draw(gs_dates("2026-01-01", "2026-12-31"))
  days <- tc$draw(gs_integers(0, 30))
  list(start = start, end = start + days)
})
str(hegel_examples(date_ranges, 2))
```

    ## List of 2
    ##  $ :List of 2
    ##   ..$ start: Date[1:1], format: "2026-01-01"
    ##   ..$ end  : Date[1:1], format: "2026-01-01"
    ##  $ :List of 2
    ##   ..$ start: Date[1:1], format: "2026-12-31"
    ##   ..$ end  : Date[1:1], format: "2027-01-25"

You can also draw straight into your test, one value after another. Use
[`gs_composite()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
when several tests need the same thing.

## Text that follows rules

For text that a pattern can describe, use
[`gs_from_regex()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md).
For anything with structure, such as code or a file format,
[`gs_from_lark()`](https://dyfanjones.github.io/hegel-r/reference/gs_from_lark.md)
takes a grammar:

``` r

settings <- gs_from_lark(r"---(
  start: line+
  line: NAME "=" value "\n"
  value: NUMBER | "true" | "false" | list
  list: "[" [value ("," value)*] "]"
  NAME: /[a-z]{1,5}/
  NUMBER: /[0-9]{1,3}/
)---", max_size = 40)
cat(hegel_examples(settings, 6)[[6]])
```

    ## zbady=975
    ## hknpp=526
    ## dhfct=3
    ## w=532

This makes valid but unusual input for a parser, which is hard to write
by hand. Small letters are for rules, and capitals are for pieces of
text. The [help
page](https://dyfanjones.github.io/hegel-r/reference/gs_from_lark.md)
explains the rest.

## Data frames

Give a generator for each column. For an ID that never repeats, use
`gs_vectors(..., unique = TRUE)`:

``` r

orders <- gs_data_frames(
  id = gs_vectors(gs_integers(1, 1000), unique = TRUE),
  group = gs_factors(c("a", "b")),
  value = gs_integers(0, 100, allow_na = TRUE),
  min_rows = 1,
  max_rows = 4
)
hegel_examples(orders, 2)
```

    ## [[1]]
    ##   id group value
    ## 1  1     a     0
    ## 
    ## [[2]]
    ##   id group value
    ## 1  6     a    89

Use `unique_by` when only part of a value can’t repeat.
[`gs_lists()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
has it too, so this makes users with different IDs:
`gs_lists(user, unique_by = \(x) x$id)`.

Without `min_rows`, some data frames have no rows. Leave it out if you
can, because they often cause bugs. For a tibble, add
`|> gs_map(tibble::as_tibble)`.

## Nested values

Some values contain more of the same, such as JSON, or folders inside
folders. Give
[`gs_recursive()`](https://dyfanjones.github.io/hegel-r/reference/gs_recursive.md)
the simplest values, and a function that puts smaller values together:

``` r

json <- gs_recursive(
  gs_one_of(gs_integers(), gs_booleans(), gs_text(max_size = 5)),
  function(children) gs_lists(children)
)
str(hegel_examples(json, 4))
```

    ## List of 4
    ##  $ : int 0
    ##  $ : list()
    ##  $ :List of 21
    ##   ..$ : int 219
    ##   ..$ : logi TRUE
    ##   ..$ : int -255
    ##   ..$ : logi TRUE
    ##   ..$ : int -8
    ##   ..$ : logi FALSE
    ##   ..$ : logi FALSE
    ##   ..$ : chr "ÂÂÂÂ"
    ##   ..$ : logi FALSE
    ##   ..$ :List of 1
    ##   .. ..$ : chr "»"
    ##   ..$ :List of 2
    ##   .. ..$ : logi FALSE
    ##   .. ..$ : logi TRUE
    ##   ..$ :List of 3
    ##   .. ..$ : logi FALSE
    ##   .. ..$ : int -313
    ##   .. ..$ : int -5502012
    ##   ..$ :List of 7
    ##   .. ..$ : logi FALSE
    ##   .. ..$ : int 36288136
    ##   .. ..$ : logi TRUE
    ##   .. ..$ : chr "\u009a"
    ##   .. ..$ : chr "NaN"
    ##   .. ..$ : chr "\u0090\U{0357c1}ÇÇj"
    ##   .. ..$ : logi FALSE
    ##   ..$ : int 5418
    ##   ..$ : logi TRUE
    ##   ..$ : logi FALSE
    ##   ..$ :List of 5
    ##   .. ..$ : int -8064047
    ##   .. ..$ : logi FALSE
    ##   .. ..$ : int -418
    ##   .. ..$ : chr ""
    ##   .. ..$ : int -256
    ##   ..$ : chr "COM1"
    ##   ..$ : chr "Î\025Î"
    ##   ..$ : logi FALSE
    ##   ..$ : int 638466121
    ##  $ : int -597

hegel decides how deep to go, and keeps the total size under control.
For a faster test, set a lower `max_leaves`.

## Your own kind of generator

Any of the above can go in a function, which is enough for most
packages:

``` r

gs_postcodes <- function() gs_from_regex("[A-Z]{2}[0-9]{1,2} [0-9][A-Z]{2}")
unlist(hegel_examples(gs_postcodes(), 3))
```

    ## [1] "AA0 0AA" "GH5 2WJ" "RH6 7AZ"

If you want an object with options that others can inspect, see
[`new_generator()`](https://dyfanjones.github.io/hegel-r/reference/new_generator.md).

## Good generators shrink well

hegel shrinks towards simple values: zero, empty, and the first choice.
So put the simplest option first in
[`gs_sampled_from()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
and
[`gs_one_of()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md).

Make every random choice with a generator too.
[`runif()`](https://rdrr.io/r/stats/Uniform.html) and
[`sample()`](https://rdrr.io/r/base/sample.html) work inside a test, and
give the same numbers each time, but hegel can’t shrink them.

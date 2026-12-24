# Strings and raw vectors

`gs_text()` makes a string and `gs_characters()` makes a single
character. `gs_from_regex()` makes strings that match a pattern.
`gs_binary()` makes a raw vector. The others make strings in common
formats.

## Usage

``` r
gs_text(
  alphabet = NULL,
  min_size = 0,
  max_size = NULL,
  codec = NULL,
  min_codepoint = NULL,
  max_codepoint = NULL,
  categories = NULL,
  exclude_categories = NULL,
  include_characters = NULL,
  exclude_characters = NULL,
  encodings = "UTF-8",
  allow_na = FALSE
)

gs_characters(
  codec = NULL,
  min_codepoint = NULL,
  max_codepoint = NULL,
  categories = NULL,
  exclude_categories = NULL,
  include_characters = NULL,
  exclude_characters = NULL
)

gs_from_regex(regex, fullmatch = TRUE, alphabet = NULL)

gs_binary(min_size = 0, max_size = NULL)

gs_emails()

gs_urls()

gs_domains(max_length = 255)

gs_ip_addresses(v = NULL)

gs_uuids(version = NULL)
```

## Arguments

- alphabet:

  The characters to use: a string, or a vector of strings. Can't be
  combined with the other arguments that choose characters.

- min_size, max_size:

  Fewest and most characters (or bytes). `NULL` leaves the maximum to
  the engine.

- codec:

  Limit characters to `"ascii"`, `"latin-1"` or `"utf-8"`.

- min_codepoint, max_codepoint:

  Limit characters to a range of codepoints.

- categories, exclude_categories:

  Unicode categories to use or leave out, such as `"L"` for letters or
  `"Nd"` for digits.

- include_characters, exclude_characters:

  Characters to add or leave out.

- encodings:

  Encodings to mark strings with: `"UTF-8"`, `"latin1"` or both. Latin-1
  only has 256 characters, so those strings use fewer of them.

- allow_na:

  If `TRUE`, `NA` can be generated.

- regex:

  A pattern in the syntax of Python's `re` module, which is close to
  `perl = TRUE`.

- fullmatch:

  If `TRUE`, the whole string matches the pattern. If `FALSE`, there can
  be other text around the match.

- max_length:

  Longest domain name.

- v:

  IP version, 4 or 6. `NULL` gives both.

- version:

  UUID version, from 1 to 5. `NULL` gives any.

## Value

A generator.

## Details

By default, text can contain any Unicode character, including emoji,
combining marks and control characters. The exception is the NUL
character, which R strings can't hold. Strings are marked as UTF-8,
unless you ask for others with `encodings`.

## Encodings

R can hold text in several encodings, and marks each string with its
own. Code written in C, C++ or Rust often assumes that everything is
UTF-8, and gives wrong results for the rest. To check for that, use
`encodings = c("UTF-8", "latin1")`.

[`identical()`](https://rdrr.io/r/base/identical.html) treats `"\u00e9"`
as the same string in either encoding, so your code should give the same
result too:

    x <- tc$draw(gs_text(encodings = c("UTF-8", "latin1")))
    expect_identical(my_function(x), my_function(enc2utf8(x)))

## Examples

``` r
hegel_examples(gs_text(max_size = 8, codec = "ascii"), 3)
#> [[1]]
#> [1] ""
#> 
#> [[2]]
#> [1] "false"
#> 
#> [[3]]
#> [1] "\001\004$$\004\004\001\004"
#> 
hegel_examples(gs_from_regex("[A-Z]{2}[0-9]{3}"), 3)
#> [[1]]
#> [1] "AA000"
#> 
#> [[2]]
#> [1] "GH502"
#> 
#> [[3]]
#> [1] "RH647"
#> 
hegel_examples(gs_uuids(version = 4), 2)
#> [[1]]
#> [1] "00000000-0000-4000-8000-000000000000"
#> 
#> [[2]]
#> [1] "00000000-0000-4008-8000-000000000001"
#> 
```

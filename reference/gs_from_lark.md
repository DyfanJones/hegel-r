# Text from a grammar

For testing anything that reads structured text, such as a parser. You
describe the text with a grammar, and get text that follows it. This
tries valid but unusual input that is hard to write by hand.

## Usage

``` r
gs_from_lark(
  grammar,
  start = NULL,
  alphabet = NULL,
  max_size = NULL,
  max_depth = NULL
)
```

## Arguments

- grammar:

  The grammar: a string, or a vector of lines, as from
  [`readLines()`](https://rdrr.io/r/base/readLines.html).

- start:

  The rule to begin with. `NULL` uses `start`.

- alphabet:

  The characters that patterns can use: a string, or a vector of
  strings. `NULL` allows any.

- max_size:

  Most characters in the text. `NULL` leaves it to the engine, which
  allows 8192.

- max_depth:

  How deeply rules can nest. `NULL` leaves it to the engine, which
  allows 200.

## Value

A generator of strings.

## Details

Grammars are written in the syntax of
[Lark](https://lark-parser.readthedocs.io/en/stable/grammar.html), a
parser for Python. You don't need Lark itself. In short:

- Rules have names in small letters, and are made of other rules.
  Generation begins with the rule called `start`.

- Terminals have names in capitals, and are text: a `"string"` or a
  `/pattern/`.

- `|` means "or", `?` means "maybe", `*` means "any number of", and `+`
  means "one or more".

- `%import common.NUMBER` uses a terminal that comes with Lark. Others
  include `common.INT`, `common.WORD`, `common.ESCAPED_STRING` and
  `common.WS`.

- `%ignore WS` allows white space between terminals.

Text can be long unless you set `max_size`, often thousands of
characters.

`%import` only works for the grammars that come with Lark, and
`%declare` isn't supported.

Grammars often have quotes and backslashes in them, so raw strings are
handy for writing them. Use `r"---(...)---"`, as `r"(...)"` would end at
the first `")"` in the grammar.

## See also

[`gs_from_regex()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
for text that a pattern can describe.

## Examples

``` r
sums <- gs_from_lark('
  start: value (("+" | "-" | "*") value)*
  value: NUMBER | "(" start ")"
  NUMBER: /[0-9]{1,3}/
', max_size = 20)
unlist(hegel_examples(sums, 5))
#> [1] "0"      "813*06" "0"      "03"     "886"   

# R should be able to read all of them
hegel_test(function(tc) {
  x <- tc$draw(sums)
  stopifnot(is.numeric(eval(parse(text = x))))
})
```

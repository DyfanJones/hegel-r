#' Text from a grammar
#'
#' For testing anything that reads structured text, such as a parser. You describe the
#' text with a grammar, and get text that follows it. This tries valid but unusual input
#' that is hard to write by hand.
#'
#' Grammars are written in the syntax of [Lark](https://lark-parser.readthedocs.io/en/stable/grammar.html),
#' a parser for Python. You don't need Lark itself. In short:
#'
#' * Rules have names in small letters, and are made of other rules. Generation begins
#'   with the rule called `start`.
#' * Terminals have names in capitals, and are text: a `"string"` or a `/pattern/`.
#' * `|` means "or", `?` means "maybe", `*` means "any number of", and `+` means "one or
#'   more".
#' * `%import common.NUMBER` uses a terminal that comes with Lark. Others include
#'   `common.INT`, `common.WORD`, `common.ESCAPED_STRING` and `common.WS`.
#' * `%ignore WS` allows white space between terminals.
#'
#' Text can be long unless you set `max_size`, often thousands of characters.
#'
#' `%import` only works for the grammars that come with Lark, and `%declare` isn't supported.
#'
#' Grammars often have quotes and backslashes in them, so raw strings are handy for writing
#' them. Use `r"---(...)---"`, as `r"(...)"` would end at the first `")"` in the grammar.
#'
#' @param grammar The grammar: a string, or a vector of lines, as from [readLines()].
#' @param start The rule to begin with. `NULL` uses `start`.
#' @param alphabet The characters that patterns can use: a string, or a vector of strings.
#'   `NULL` allows any.
#' @param max_size Most characters in the text. `NULL` leaves it to the engine, which
#'   allows 8192.
#' @param max_depth How deeply rules can nest. `NULL` leaves it to the engine, which allows
#'   200.
#' @return A generator of strings.
#' @seealso [gs_from_regex()] for text that a pattern can describe.
#' @export
#' @examples
#' sums <- gs_from_lark('
#'   start: value (("+" | "-" | "*") value)*
#'   value: NUMBER | "(" start ")"
#'   NUMBER: /[0-9]{1,3}/
#' ', max_size = 20)
#' unlist(hegel_examples(sums, 5))
#'
#' # R should be able to read all of them
#' hegel_test(function(tc) {
#'   x <- tc$draw(sums)
#'   stopifnot(is.numeric(eval(parse(text = x))))
#' })
gs_from_lark <- function(
  grammar,
  start = NULL,
  alphabet = NULL,
  max_size = NULL,
  max_depth = NULL
) {
  if (!is.character(grammar) || !length(grammar) || anyNA(grammar)) {
    invalid_argument("`grammar` must be a string, or a vector of lines.")
  }
  if (!is.null(start)) {
    check_string(start, "start")
  }
  # 0 is the engine's default.
  limit <- function(x, arg, most) {
    if (is.null(x)) {
      return(0)
    }
    if (!is_whole(x) || x < 1 || x > most) {
      invalid_argument(
        "`",
        arg,
        "` must be NULL, or a whole number from 1 to ",
        most,
        "."
      )
    }
    x
  }
  sizes <- as.double(c(
    limit(max_size, "max_size", 1048576),
    limit(max_depth, "max_depth", 500)
  ))
  # Always given an alphabet, so that it can't include NUL.
  letters <- if (is.null(alphabet)) gs_text() else gs_text(alphabet)
  compiled <- new_strings(
    "lark",
    paste(enc2utf8(grammar), collapse = "\n"),
    start,
    sizes,
    letters$strings
  )
  new_generator(
    "hegel_lark",
    compiled = compiled,
    name = "from_lark",
    ptype = character()
  )
}

#' @export
do_draw.hegel_lark <- function(generator, tc) {
  or_stop(.Call(C_draw_grammar, tc$handle, string_handle(generator$compiled)))
}

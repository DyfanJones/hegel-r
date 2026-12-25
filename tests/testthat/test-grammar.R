sums <- r"---(
  start: value (("+" | "-" | "*") value)*
  value: NUMBER | "(" start ")"
  NUMBER: /[0-9]{1,3}/
)---"

test_that("gs_from_lark() makes text that follows the grammar", {
  x <- unlist(sample_of(gs_from_lark(sums, max_size = 20), 200))
  expect_type(x, "character")
  expect_lte(max(nchar(x)), 20)
  expect_true(all(vapply(x, function(s) is.numeric(eval(parse(text = s))), NA)))
  for (part in c("(", "+", "-", "*")) {
    expect_true(any(grepl(part, x, fixed = TRUE)), label = part)
  }
})

test_that("it shrinks to short text", {
  message <- failure_message(
    function(tc) {
      x <- tc$draw(gs_from_lark(sums, max_size = 30))
      stopifnot(!grepl("(", x, fixed = TRUE))
    },
    print_blob = FALSE
  )
  expect_match(message, "x <- \"(0)\"", fixed = TRUE)
})

test_that("options and Lark's own grammars work", {
  grammar <- c(
    "%import common.INT",
    "%import common.WS",
    "%ignore WS",
    "list: INT (\",\" INT)*"
  )
  x <- unlist(sample_of(
    gs_from_lark(grammar, start = "list", max_size = 15),
    100
  ))
  expect_true(all(grepl("^[0-9, \t\f\r\n]+$", x)))
  expect_true(any(grepl(",", x)))

  letters <- unlist(sample_of(
    gs_from_lark("start: /\\w+/", alphabet = "ab\u00e9", max_size = 5),
    100
  ))
  expect_true(all(grepl("^[ab\u00e9]+$", letters)))
  expect_identical(unique(Encoding(letters[grepl("\u00e9", letters)])), "UTF-8")

  # No text can hold NUL.
  expect_length(
    sample_of(gs_from_lark("start: /[\\x00-\\x05]+/", max_size = 5), 50),
    50
  )
})

test_that("it works inside other generators", {
  word <- gs_from_lark("start: /[ab]/")
  x <- sample_of(gs_vectors(word, max_size = 3), 50)
  expect_true(all(vapply(x, is.character, NA)))
  df <- sample_of(gs_data_frames(w = word, max_rows = 3), 20)
  expect_true(all(vapply(df, function(d) is.character(d$w), NA)))
})

test_that("mistakes in the grammar are reported when it is made", {
  bad <- function(pattern, ...) {
    expect_error(gs_from_lark(...), pattern, class = "hegel_invalid_argument")
  }
  bad("'foo' used but not defined", "start: foo")
  bad("Unterminated string", "start: \"a")
  bad("Start rule 'start' is not defined", "a: \"b\"")
  bad("smallest string", "start: \"abc\"", max_size = 2)
  bad("mine.lark", "%import mine.X\nstart: X")
  bad("must be a string", 1)
  bad("`max_size`", "start: \"a\"", max_size = 0)
  bad("`max_depth`", "start: \"a\"", max_depth = 501)
  bad("`start`", "start: \"a\"", start = 1)
})

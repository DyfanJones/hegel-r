# The lines shown for a test that ends with stop("END").
shown_in <- function(fn, ...) {
  msg <- failure_message(fn, print_blob = FALSE, ...)
  strsplit(sub("\nEND$", "", msg), "\n")[[1]]
}
# The same for a function that doesn't fail. Its draws aren't named after variables, as
# hegel only sees the source of the function around it.
shown <- function(f, ...) {
  shown_in(
    function(tc) {
      f(tc)
      stop("END")
    },
    ...
  )
}

test_that("draws are named after their variables", {
  expect_equal(
    shown_in(function(tc) {
      x <- tc$draw(gs_integers())
      # fmt: skip
      y = tc$draw(gs_booleans())
      tc$draw(gs_none())
      tc$draw(gs_none())
      stop("END")
    }),
    c("x <- 0L", "y <- FALSE", "draw_1 <- NULL", "draw_2 <- NULL")
  )
})

test_that("identical draws keep their own names", {
  expect_equal(
    shown_in(function(tc) {
      a <- tc$draw(gs_integers())
      b <- tc$draw(gs_integers())
      stop("END")
    }),
    c("a <- 0L", "b <- 0L")
  )
})

test_that("repeated and explicit names are numbered", {
  expect_equal(
    shown_in(function(tc) {
      for (i in 1:2) {
        x <- tc$draw(gs_none())
      }
      tc$draw(gs_none(), "n")
      tc$draw(gs_none(), "n")
      stop("END")
    }),
    c("x_1 <- NULL", "x_2 <- NULL", "n_1 <- NULL", "n_2 <- NULL")
  )
  expect_equal(
    shown_in(function(tc) {
      x <- tc$draw(gs_none())
      x <- tc$draw(gs_booleans())
      stop("END")
    }),
    c("x_1 <- NULL", "x_2 <- FALSE")
  )
})

test_that("a draw that is changed before it is assigned says what it was for", {
  expect_equal(
    shown_in(function(tc) {
      x <- as.character(tc$draw(gs_integers()))
      y <- {
        z <- tc$draw(gs_integers())
        z + 1L
      }
      stop("END")
    }),
    c("draw_1 <- 0L  # used for x", "z <- 0L")
  )
})

test_that("silent and nested draws aren't shown, and notes are", {
  pair <- gs_composite(function(tc) {
    c(tc$draw(gs_integers()), tc$draw(gs_integers()))
  })
  expect_equal(
    shown(function(tc) {
      tc$draw_silent(gs_integers())
      tc$draw(pair)
      tc$note("a note")
    }),
    c("draw_1 <- c(0L, 0L)", "a note")
  )
})

test_that("assume() discards test cases", {
  seen <- integer()
  hegel_test(
    function(tc) {
      x <- tc$draw(gs_integers(0, 1000))
      tc$assume(x %% 2L == 0L)
      seen <<- c(seen, x)
    },
    seed = 1
  )
  expect_true(length(seen) > 0 && all(seen %% 2L == 0L))
  expect_error(
    hegel_test(function(tc) tc$assume(NA)),
    class = "hegel_invalid_argument"
  )
})

test_that("target() finds larger scores", {
  best <- function(use) {
    top <- 0
    hegel_test(
      function(tc) {
        x <- tc$draw(gs_integers(0, 1e6))
        if (use) {
          tc$target(x)
        }
        top <<- max(top, x)
      },
      seed = 1,
      test_cases = 200
    )
    top
  }
  expect_gte(best(TRUE), best(FALSE))
})

test_that("events are summarised", {
  out <- capture.output(hegel_test(
    function(tc) {
      x <- tc$draw(gs_integers())
      tc$event("seen")
      tc$event_value("size", abs(x))
    },
    show_statistics = TRUE,
    seed = 1
  ))
  expect_match(out, "seen: 100.0% of test cases", all = FALSE)
  expect_match(out, "size", all = FALSE)
})

test_that("a test case can't be used after it ends", {
  kept <- NULL
  hegel_test(function(tc) kept <<- tc, test_cases = 1, seed = 1)
  expect_error(kept$draw(gs_integers()), "no longer active")
  expect_output(print(kept), "hegel_test_case")
})

test_that("the largest number is written by name", {
  largest <- .Machine$double.xmax
  expect_identical(format_value(largest), ".Machine$double.xmax")
  expect_identical(
    format_value(c(a = -largest, b = NA, c = 2)),
    "c(a = -.Machine$double.xmax, b = NA_real_, c = 2)"
  )
  expect_identical(
    format_value(matrix(c(largest, 1), 1)),
    "matrix(c(.Machine$double.xmax, 1), nrow = 1, ncol = 2)"
  )
})

test_that("each number is compared with its own copy", {
  largest <- .Machine$double.xmax
  expect_true(is_close(
    c(largest, largest, 0.1),
    c(largest, largest, 0.1 + 1e-16)
  ))
  expect_false(is_close(c(largest, largest, 0.1), c(largest, largest, 0.2)))
  expect_false(is_close(c(1, NA), c(NA, 1)))
  expect_false(is_close(Inf, largest))
  expect_false(is_close(c(a = 1), c(b = 1)))
  expect_false(is_close(list(1, "a"), list(1, "b")))
  expect_true(is_close(list(1, NULL, sum), list(1, NULL, sum)))
})

test_that("numbers that R can't read from their digits are written exactly", {
  # As on ARM.
  local_mocked_bindings(plain_code = function(x) {
    if (length(x) == 1L && x == 0.1) "0.1" else "0"
  })
  expect_identical(format_value(0.1), "0.1")
  expect_identical(format_value(2^-1000), "0x1p-1000")
  expect_identical(format_value(2^-1074), "1 * 2^-1074")
  expect_identical(format_value(-3 * 2^-1050), "-50331648 * 2^-1074")
  expect_identical(
    format_value(c(a = 0.1, b = 2^-1074)),
    "c(a = 0.1, b = 1 * 2^-1074)"
  )
})

test_that("very small and large numbers can be pasted back into R", {
  for (x in c(2^-1074, -3 * 2^-1060, 2^-1022, 1.9e-308, 4.2e-306, 1.3e308)) {
    expect_true(is_close(eval(parse(text = format_value(x))), x))
  }
})

# The code for `x` must make it again.
expect_reads_back <- function(x, start) {
  code <- format_value(x)
  expect_true(startsWith(code, start), info = code)
  expect_equal(eval(parse(text = code)), x)
}

test_that("a list column is written as code", {
  x <- data.frame(id = 1:2)
  x$tags <- list("a", c("b", "c"))
  expect_reads_back(x, "structure(list(id = 1:2, tags = list(")
})

test_that("a tibble is written as code", {
  skip_if_not_installed("tibble")
  make <- tibble::tibble
  expect_reads_back(make(id = 1:2, `a b` = list(1, "x")), "tibble::tibble(\n")
  expect_reads_back(make(id = integer()), "tibble::tibble(\n")
  expect_reads_back(make(.rows = 3), "tibble::tibble(.rows = 3)")
  expect_reads_back(structure(make(id = 1), extra = 1), "structure(")
})

test_that("a data.table is written as code", {
  skip_if_not_installed("data.table")
  make <- data.table::data.table
  expect_reads_back(
    make(id = 1:2, `a b` = list(1, "x")),
    "data.table::data.table("
  )
  # A key can't be given in the same way. There must be no pointer.
  code <- format_value(make(id = 2:1, key = "id"))
  expect_no_match(code, "pointer")
  expect_identical(attr(eval(parse(text = code)), "sorted"), "id")
})

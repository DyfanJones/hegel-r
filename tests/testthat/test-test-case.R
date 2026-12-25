shown <- function(f, ...) {
  msg <- failure_message(
    function(tc) {
      f(tc)
      stop("END")
    },
    print_blob = FALSE,
    ...
  )
  strsplit(sub("\nEND$", "", msg), "\n")[[1]]
}
# Report draws for a function whose own source has the draws.
shown_in <- function(fn) {
  msg <- failure_message(fn, print_blob = FALSE)
  strsplit(sub("\nEND$", "", msg), "\n")[[1]]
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

my_sort <- function(x) sort(unique(x))

test_that("a true property passes and runs the requested number of cases", {
  calls <- 0
  hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      calls <<- calls + 1
    },
    test_cases = 50,
    seed = 1
  )
  expect_equal(calls, 50)
})

test_that("a run is one expectation", {
  n <- 0
  withCallingHandlers(
    hegel_test(
      function(tc) {
        tc$draw(gs_integers())
        expect_true(TRUE)
      },
      seed = 1
    ),
    expectation = function(e) n <<- n + 1
  )
  expect_equal(n, 1)
})

test_that("failures shrink, and are reported in Hegel's format", {
  msg <- failure_message(function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    if (!identical(my_sort(x), sort(x))) stop("not sorted")
  })
  # The same code as the same test in Hegel's Python README.
  expect_equal(
    msg,
    paste(
      "x <- c(0L, 0L)",
      "not sorted",
      "",
      "To reproduce this failure, add this argument to hegel_test():",
      "    reproduce_failure = \"AXicY2VgYGBkZOBiZEBhMAAAAd8AIQ==\"",
      sep = "\n"
    )
  )
})

test_that("the test's own condition is raised", {
  custom <- function() {
    stop(structure(
      class = c("my_error", "error", "condition"),
      list(message = "mine", call = NULL)
    ))
  }
  e <- failure(function(tc) {
    tc$draw(gs_integers())
    custom()
  })
  expect_s3_class(e, "my_error")
  e <- failure(function(tc) {
    x <- tc$draw(gs_integers())
    expect_lt(x, 10)
  })
  expect_equal(class(e)[[1]], "expectation_failure")
  expect_match(conditionMessage(e), "x <- 10L", fixed = TRUE)
  e <- failure(function(tc) tc$draw(gs_integers()) + "a")
  expect_match(conditionMessage(e), "non-numeric")
})

test_that("several failures can be reported", {
  two_bugs <- function(tc) {
    x <- tc$draw(gs_integers())
    if (x > 100) {
      stop("too big")
    }
    if (x < -100) base::stop("too small")
  }
  e <- failure(two_bugs, report_multiple_failures = TRUE)
  expect_s3_class(e, "hegel_multiple_failures")
  expect_match(conditionMessage(e), "failed with 2 distinct failures")
  expect_match(conditionMessage(e), "x <- 101L", fixed = TRUE)
  expect_match(conditionMessage(e), "x <- -101L", fixed = TRUE)
  # A message that varies is still one bug.
  msg <- failure_message(
    function(tc) {
      x <- tc$draw(gs_integers())
      if (x > 10) stop(paste("bad value", x))
    },
    report_multiple_failures = TRUE
  )
  expect_no_match(msg, "distinct")
  expect_match(msg, "bad value 11")
})

test_that("reproduce_failure replays one failure", {
  code <- function(msg) sub(".*reproduce_failure = \"([^\"]+)\".*", "\\1", msg)
  calls <- integer()
  small <- function(tc) {
    x <- tc$draw(gs_integers())
    calls <<- c(calls, x)
    stopifnot(x < 1000)
  }
  blob <- code(failure_message(small))
  calls <- integer()
  e <- tryCatch(hegel_test(small, reproduce_failure = blob), error = identity)
  expect_match(conditionMessage(e), "x <- 1000L", fixed = TRUE)
  expect_no_match(conditionMessage(e), "To reproduce")
  expect_equal(unique(calls), 1000L)
  expect_error(
    hegel_test(function(tc) tc$draw(gs_integers()), reproduce_failure = blob),
    class = "hegel_did_not_reproduce"
  )
  expect_error(
    hegel_test(small, reproduce_failure = "nonsense"),
    class = "hegel_invalid_argument"
  )
})

test_that("explicit test cases run first", {
  seen <- integer()
  f <- function(tc) {
    x <- tc$draw(gs_integers())
    seen <<- c(seen, x)
    if (x == 123L) stop("boom")
  }
  hegel_test(
    f,
    explicit_test_cases = list(list(x = 7L), list(8L)),
    seed = 2,
    test_cases = 5
  )
  expect_equal(seen[1:2], 7:8)
  msg <- failure_message(f, explicit_test_cases = list(list(x = 123L)))
  expect_equal(msg, "x <- 123L\nboom")

  bad <- function(cases, fn = f) {
    hegel_test(fn, explicit_test_cases = cases, seed = 1)
  }
  expect_error(bad(list(list(y = 1L))), "no value for the draw `x`")
  expect_error(bad(list(list(x = 1L, y = 1L))), "never drawn: `y`")
  expect_error(
    bad(list(list(x = 1L)), function(tc) {
      x <- tc$draw(gs_integers())
      tc$assume(x > 5)
    }),
    "must not be rejected"
  )
  expect_error(bad(list(1L)), "list of lists")
})

test_that("runs that can't finish give typed errors", {
  expect_error(
    hegel_test(function(tc) tc$reject(), seed = 1),
    class = "hegel_run_error"
  )
})

test_that("random numbers are repeatable in the test and restored outside it", {
  set.seed(42)
  expected <- runif(2)
  set.seed(42)
  first <- runif(1)
  seen <- numeric()
  hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      seen <<- c(seen, runif(1))
    },
    test_cases = 5,
    seed = 1
  )
  expect_length(unique(seen), 1)
  expect_identical(c(first, runif(1)), expected)
})

test_that("random numbers are reset for each test case that uses them", {
  seen <- list()
  hegel_test(
    function(tc) {
      x <- tc$draw(gs_integers(0, 1))
      if (x == 1L) seen[[length(seen) + 1L]] <<- c(runif(1), rnorm(1))
    },
    seed = 1
  )
  expect_gt(length(seen), 1)
  expect_length(unique(seen), 1)
})

test_that("errors the test handles itself aren't failures", {
  hegel_test(
    function(tc) {
      x <- tc$draw(gs_integers())
      y <- tryCatch(stop("inner"), error = function(e) 1)
      z <- try(stop("inner"), silent = TRUE)
      stopifnot(y == 1, inherits(z, "try-error"))
    },
    seed = 1
  )
})

test_that("clean-up code in the test function runs for every case", {
  started <- 0
  finished <- 0
  try(
    hegel_test(
      function(tc) {
        started <<- started + 1
        on.exit(finished <<- finished + 1)
        stopifnot(tc$draw(gs_integers()) < 10)
      },
      seed = 1
    ),
    silent = TRUE
  )
  expect_gt(started, 1)
  expect_equal(finished, started)
})

test_that("warnings are kept, once each", {
  w <- capture_warnings(hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      warning("careful")
    },
    seed = 1
  ))
  expect_equal(w, "careful")
})

test_that("tests can be nested, and a broken one doesn't affect the next", {
  hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      hegel_test(
        function(tc) stopifnot(is.integer(tc$draw(gs_integers()))),
        test_cases = 3,
        seed = 1
      )
    },
    test_cases = 3,
    seed = 1
  )
  expect_error(
    hegel_test(function(tc) tc$draw(1)),
    class = "hegel_invalid_argument"
  )
  hegel_test(function(tc) tc$draw(gs_integers()), test_cases = 3, seed = 1)
})

test_that("misuse is never reported as a failed property", {
  e <- failure(function(tc) {
    x <- tc$draw(gs_integers())
    tc$draw(x)
  })
  expect_s3_class(e, "hegel_invalid_argument")
  expect_no_match(conditionMessage(e), "reproduce")
})

test_that("arguments are checked", {
  expect_error(hegel_test(1), "must be a function")
  expect_error(hegel_test(function() 1), "first argument")
  expect_error(
    hegel_test(function(tc) tc$draw(gs_integers)),
    "forget to call it"
  )
})

test_that("nothing is written to the working directory", {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old))
  try(
    hegel_test(function(tc) stopifnot(tc$draw(gs_integers()) < 5)),
    silent = TRUE
  )
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
})

test_that("a database saves failures when asked", {
  dir <- tempfile()
  f <- function(tc) stopifnot(tc$draw(gs_integers()) < 5)
  try(hegel_test(f, database = dir, database_key = "k"), silent = TRUE)
  expect_true(length(list.files(dir, recursive = TRUE)) > 0)
})

test_that("returning FALSE is a failure", {
  msg <- failure_message(function(tc) {
    x <- tc$draw(gs_integers())
    x < 5
  })
  expect_match(msg, "^x <- 5L\nThe test returned `FALSE`.*stopifnot")
  # As from comparing part of a named vector.
  expect_match(failure_message(function(tc) c(a = 1) > 2), "returned `FALSE`")
  expect_error(
    hegel_test(
      function(tc) tc$draw(gs_integers()) < 5,
      explicit_test_cases = list(list(9L))
    ),
    "returned `FALSE`"
  )
})

test_that("FALSE is fine if it is invisible, or part of something else", {
  passes <- function(fn) expect_no_error(hegel_test(fn, test_cases = 5))
  passes(function(tc) x <- FALSE)
  passes(function(tc) expect_false(FALSE))
  passes(function(tc) invisible(FALSE))
  passes(function(tc) c(FALSE, FALSE))
  passes(function(tc) NA)
  passes(function(tc) NULL)
})

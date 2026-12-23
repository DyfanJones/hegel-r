test_that("a true property passes and runs the requested number of cases", {
  calls <- 0
  check_property(function(x) calls <<- calls + 1, x = gen_integer(), .tests = 50, .seed = 1)
  expect_equal(calls, 50)
})

test_that("failures shrink to the smallest example", {
  expect_match(failure_message(function(x) stopifnot(x <= 37), x = gen_integer()), "x = 38L\n")
  my_sort <- function(x) sort(unique(x))
  msg <- failure_message(
    function(x) expect_equal(my_sort(x), sort(x)),
    x = gen_integer(len = c(0, 50))
  )
  expect_match(msg, "x = c(0L, 0L)", fixed = TRUE)
})

test_that("NA is only reported when it matters", {
  ints <- gen_integer(len = c(0, 9), na = TRUE)
  expect_match(failure_message(function(x) stopifnot(length(x) < 2), x = ints), "c(0L, 0L)", fixed = TRUE)
  expect_match(failure_message(function(x) stopifnot(!anyNA(x)), x = ints), "x = NA_integer_")
})

test_that("stop(), stopifnot(), primitive errors and expectations all count as failures", {
  expect_match(failure_message(function(x) stop("boom"), x = gen_integer()), "boom")
  expect_match(failure_message(function(x) stopifnot(FALSE), x = gen_integer()), "FALSE is not TRUE")
  expect_match(failure_message(function(x) x + "a", x = gen_integer()), "non-numeric")
  expect_match(failure_message(function(x) expect_true(FALSE), x = gen_integer()), "TRUE")
})

test_that("different bugs can be reported separately", {
  msg <- failure_message(
    function(x) {
      if (x > 100) stop("too big")
      if (x < -100) base::stop("too small")
    },
    x = gen_integer(), .all_failures = TRUE
  )
  expect_match(msg, "Failure 1 of 2")
  expect_match(msg, "x = 101L")
  expect_match(msg, "x = -101L")
})

test_that("a varying message doesn't split one bug into many", {
  msg <- failure_message(
    function(x) if (x > 10) stop(paste("bad value", x)),
    x = gen_integer(), .all_failures = TRUE
  )
  expect_no_match(msg, "Failure 1 of")
  expect_match(msg, "x = 11L")
})

test_that("a failure can be replayed", {
  prop <- function(x) stopifnot(x < 1000)
  msg <- failure_message(prop, x = gen_integer())
  code <- sub(".*[.]reproduce = \"([^\"]+)\".*", "\\1", msg)
  calls <- integer()
  e <- tryCatch(
    check_property(
      function(x) {
        calls <<- c(calls, x)
        prop(x)
      },
      x = gen_integer(), .reproduce = code
    ),
    hegel_falsified = identity
  )
  expect_match(conditionMessage(e), "x = 1000L")
  expect_equal(unique(calls), 1000L)
  expect_message(
    check_property(function(x) NULL, x = gen_integer(), .reproduce = code),
    "no longer gives a failure"
  )
  expect_error(check_property(prop, x = gen_integer(), .reproduce = "nonsense"), "Could not start")
})

test_that("the same seed gives the same inputs", {
  run <- function(seed) unlist(gen_sample(gen_integer(), 20, seed = seed))
  expect_identical(run(1), run(1))
  expect_false(identical(run(1), run(2)))
})

test_that("assume() discards cases", {
  seen <- integer()
  check_property(
    function(x) {
      assume(x %% 2L == 0L)
      seen <<- c(seen, x)
    },
    x = gen_integer(0, 1000), .seed = 1
  )
  expect_true(length(seen) > 0 && all(seen %% 2L == 0L))
  expect_error(
    check_property(function(x) assume(FALSE), x = gen_integer(), .seed = 1),
    "could not finish"
  )
  expect_error(assume(NA), "TRUE or FALSE")
  expect_error(assume(FALSE), "only works inside a property")
})

test_that("random numbers are repeatable in the property and restored outside it", {
  set.seed(42)
  expected <- runif(2)
  set.seed(42)
  first <- runif(1)
  seen <- numeric()
  check_property(function(x) seen <<- c(seen, runif(1)), x = gen_integer(), .tests = 5, .seed = 1)
  expect_length(unique(seen), 1)
  expect_identical(c(first, runif(1)), expected)
})

test_that("warnings are kept, once each", {
  w <- testthat::capture_warnings(
    check_property(function(x) warning("careful"), x = gen_integer(), .seed = 1)
  )
  expect_equal(w, "careful")
})

test_that("a passing property is one expectation in test_that()", {
  n <- 0
  withCallingHandlers(
    check_property(function(x) expect_true(TRUE), x = gen_integer(), .seed = 1),
    expectation = function(e) n <<- n + 1
  )
  expect_equal(n, 1)
})

test_that("generator errors are not reported as property failures", {
  bad <- gen_map(gen_integer(), function(x) stop("broken generator"))
  e <- tryCatch(check_property(function(x) NULL, x = bad), error = identity)
  expect_false(inherits(e, "hegel_falsified"))
  expect_match(conditionMessage(e), "broken generator")
  # The interrupted run is cleaned up, so the next one works.
  check_property(function(x) NULL, x = gen_integer(), .tests = 5, .seed = 1)
})

test_that("properties can be nested", {
  check_property(
    function(x) check_property(function(y) stopifnot(is.integer(y)), y = gen_integer(), .tests = 3, .seed = 1),
    x = gen_integer(), .tests = 3, .seed = 1
  )
})

test_that("arguments are checked", {
  expect_error(check_property(1, x = gen_integer()), "must be a function")
  expect_error(check_property(function(x) x), "at least one generator")
  expect_error(check_property(function(x) x, gen_integer()), "Name each generator")
  expect_error(check_property(function(x) x, x = 1), "must be a generator")
  expect_error(check_property(function(x) x, y = gen_integer()), "no argument `y`")
  expect_error(check_property(function(x) x, x = gen_integer(), .tests = 0), "positive whole")
})

test_that("nothing is written to the working directory", {
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old))
  try(check_property(function(x) stopifnot(x < 5), x = gen_integer()), silent = TRUE)
  expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0)
})

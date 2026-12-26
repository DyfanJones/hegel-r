smallest <- function(generator, fails) {
  last <- NULL
  run <- function(tc) {
    x <- tc$draw(generator)
    if (fails(x)) {
      last <<- x
      stop("found")
    }
  }
  expect_error(hegel_test(run, seed = 1), "found")
  last
}

test_that("values are close to their distribution", {
  skip_on_cran()
  expect_close <- function(generator, p) {
    x <- numeric()
    hegel_test(
      function(tc) x <<- c(x, tc$draw(generator)),
      seed = 1,
      test_cases = 2000
    )
    # The largest gap between the two curves. Hegel uses some values again.
    x <- sort(x)
    expect_lt(max(abs(p(x) - seq_along(x) / length(x))), 0.1)
  }
  expect_close(gs_normal(), pnorm)
  expect_close(gs_normal(5, 0.1), function(x) pnorm(x, 5, 0.1))
  expect_close(gs_gamma(2, 3), function(x) pgamma(x, 2, 3))
  expect_close(gs_beta(2, 5), function(x) pbeta(x, 2, 5))
})

test_that("extreme values are rare, and shrinking is quick", {
  runs <- 0
  largest <- 0
  hegel_test(
    function(tc) largest <<- max(largest, abs(tc$draw(gs_normal()))),
    seed = 1,
    test_cases = 1000
  )
  expect_lt(largest, 5)
  expect_error(hegel_test(
    function(tc) {
      runs <<- runs + 1
      stopifnot(tc$draw(gs_normal()) < 1)
    },
    seed = 1
  ))
  expect_lt(runs, 400)
})

test_that("distributions work in vectors and data frames", {
  df <- hegel_examples(gs_data_frames(x = gs_normal()), 20, seed = 1)
  expect_true(all(vapply(df, function(d) is.double(d$x), NA)))
  expect_true(0 %in% vapply(df, nrow, 1L))
  x <- hegel_examples(gs_vectors(gs_beta(1, 1), 3, 3), 5, seed = 1)
  expect_true(all(lengths(x) == 3))
})

test_that("distributions shrink towards something simple", {
  always <- function(x) TRUE
  expect_identical(smallest(gs_normal(10, 2), always), 10)
  expect_lt(smallest(gs_gamma(2), always), 1e-3)
  expect_equal(smallest(gs_normal(), function(x) x > 1), 1, tolerance = 0.02)
  expect_equal(smallest(gs_normal(), function(x) x < -1), -1, tolerance = 0.02)
  expect_equal(
    smallest(gs_beta(2, 2), function(x) x > 0.5),
    0.5,
    tolerance = 0.02
  )
})

test_that("gamma and beta values are never at their limits", {
  # The simplest digits, and the least simple.
  for (p in c(1 - 16^-8 / 2, 16^-8 / 2)) {
    expect_gt(gs_gamma(0.001)$quantile(p), 0)
    x <- gs_beta(0.001, 0.001)$quantile(p)
    expect_true(x > 0 && x < 1)
  }
})

test_that("distributions check their arguments", {
  for (code in expression(
    gs_normal("a"),
    gs_normal(Inf),
    gs_normal(sd = 0),
    gs_gamma(-1),
    gs_gamma(1, 0),
    gs_beta(1, NA)
  )) {
    expect_error(eval(code), class = "hegel_invalid_argument")
  }
})

test_that("a drawn seed gives different random numbers that repeat", {
  seen <- numeric()
  hegel_test(
    function(tc) {
      set.seed(tc$draw(gs_seeds()))
      seen <<- c(seen, rnorm(1))
    },
    seed = 1
  )
  expect_gt(length(unique(seen)), 50)

  run <- function(...) {
    tryCatch(
      hegel_test(
        function(tc) {
          set.seed(tc$draw(gs_seeds()))
          x <- rnorm(1)
          if (x > 1) stop("got ", x)
        },
        ...
      ),
      error = conditionMessage
    )
  }
  message <- run(seed = 1)
  code <- sub('.*reproduce_failure = "([^"]+)".*', "\\1", message)
  got <- function(x) sub(".*(got [0-9.]+).*", "\\1", x)
  expect_identical(got(run(reproduce_failure = code)), got(message))
})

test_that("there is a warning if only R's random numbers vary", {
  expect_warning(hegel_test(function(tc) rnorm(1)), "only ran once")
  inside <- gs_composite(function(tc) rnorm(1))
  expect_warning(hegel_test(function(tc) tc$draw(inside)), "gs_seeds")

  expect_no_warning(hegel_test(function(tc) rnorm(1), test_cases = 1))
  expect_no_warning(hegel_test(function(tc) TRUE))
  expect_no_warning(hegel_test(function(tc) {
    tc$draw(gs_booleans())
    rnorm(1)
  }))
})

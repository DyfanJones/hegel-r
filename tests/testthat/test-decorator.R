test_that("as_hegel_test() decorates a test", {
  skip_if_not_installed("adorn")
  `%@%` <- adorn::`%@%`
  good <- as_hegel_test(seed = 1) %@% function(tc) {
    x <- tc$draw(gs_vectors(gs_integers()))
    expect_identical(rev(rev(x)), x)
  }
  good()

  limit <- as_hegel_test(seed = 1) %@% function(tc, max) {
    x <- tc$draw(gs_integers())
    stopifnot(x < max)
  }
  expect_error(limit(7), "x <- 7L", fixed = TRUE)
  expect_error(limit(max = 9), "x <- 9L", fixed = TRUE)

  # Failures are still told apart.
  two_bugs <- as_hegel_test(seed = 1, report_multiple_failures = TRUE) %@% function(tc) {
    x <- tc$draw(gs_integers())
    if (x > 100) stop("too big")
    if (x < -100) base::stop("too small")
  }
  expect_error(two_bugs(), "2 distinct failures")
})

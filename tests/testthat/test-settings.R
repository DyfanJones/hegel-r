drawn <- function(...) {
  out <- integer()
  hegel_test(function(tc) out <<- c(out, tc$draw(gs_integers())), ...)
  out
}

test_that("seeds and derandomize fix the inputs", {
  expect_identical(drawn(seed = 1), drawn(seed = 1))
  expect_false(identical(drawn(seed = 1), drawn(seed = 2)))
  fixed <- function(key) drawn(derandomize = TRUE, database_key = key)
  expect_identical(fixed("a"), fixed("a"))
  expect_identical(
    drawn(seed = "18446744073709551615"),
    drawn(seed = "18446744073709551615")
  )
})

test_that("arguments override settings", {
  s <- hegel_settings(test_cases = 5, seed = 1)
  expect_length(drawn(settings = s), 5)
  expect_length(drawn(settings = s, test_cases = 7), 7)
})

test_that("bad settings are reported straight away", {
  expect_error(hegel_settings(test_cases = 0), class = "hegel_invalid_argument")
  expect_error(hegel_settings(test_cases = 1.5), "whole number")
  expect_error(hegel_settings(verbosity = "loud"), "verbosity")
  expect_error(hegel_settings(phases = "nope"), "phases")
  expect_error(
    hegel_settings(profile = "nope"),
    class = "hegel_invalid_argument"
  )
  expect_error(
    hegel_test(function(tc) 1, settings = list()),
    "hegel_settings()",
    fixed = TRUE
  )
})

test_that("profiles can be registered", {
  register_profile("tiny", hegel_settings(test_cases = 3))
  expect_length(drawn(profile = "tiny"), 3)
})

test_that("verbose output is shown", {
  out <- capture.output(hegel_test(
    function(tc) {
      x <- tc$draw(gs_integers())
    },
    verbosity = "verbose",
    test_cases = 2,
    seed = 1
  ))
  expect_match(out, "x <- ", fixed = TRUE, all = FALSE)
})

test_that("inputs are fixed on CRAN", {
  old <- Sys.getenv(
    c("_R_CHECK_PACKAGE_NAME_", "NOT_CRAN", "HEGEL_DERANDOMIZE"),
    NA,
    names = TRUE
  )
  on.exit({
    Sys.unsetenv(names(old)[is.na(old)])
    if (any(!is.na(old))) do.call(Sys.setenv, as.list(old[!is.na(old)]))
  })
  Sys.setenv(
    "_R_CHECK_PACKAGE_NAME_" = "pkg",
    NOT_CRAN = "false",
    HEGEL_DERANDOMIZE = "false"
  )
  same <- function() {
    identical(drawn(database_key = "a"), drawn(database_key = "a"))
  }
  expect_true(same())
  Sys.setenv(NOT_CRAN = "true")
  expect_false(same())
})

test_that("settings print", {
  expect_output(
    print(hegel_settings(phases = c("generate", "shrink"))),
    "phases = generate,shrink"
  )
})

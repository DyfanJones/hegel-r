# hegel_test() inside test_that(), as testthat reports it. The tests run from a
# file of their own, so that their failures aren't ours.
run_file <- function(...) {
  file <- new_test_file()
  writeLines(c("local_edition(3)", ...), file)
  test_file(file, reporter = "silent", package = NULL)
}
new_test_file <- function() {
  dir <- tempfile("hegel")
  dir.create(dir)
  file.path(dir, "test-inner.R")
}

results <- run_file(
  'test_that("mixed", {',
  "  expect_equal(1, 1)",
  "  hegel::hegel_test(function(tc) {",
  "    x <- tc$draw(hegel::gs_integers())",
  '    expect_type(x, "integer")',
  "    expect_length(x, 1)",
  "  }, seed = 1)",
  "})",
  'test_that("failure", {',
  "  hegel::hegel_test(function(tc) {",
  "    x <- tc$draw(hegel::gs_integers())",
  "    expect_lt(x, 5)", # line 13 of the file
  "  }, seed = 1)",
  "  expect_true(TRUE)",
  "})",
  'test_that("error", {',
  "  hegel::hegel_test(function(tc) {",
  "    x <- tc$draw(hegel::gs_integers())",
  '    if (x > 5) stop("boom")', # line 20
  "  }, seed = 1)",
  "})",
  'test_that("skip", {',
  "  hegel::hegel_test(function(tc) {",
  "    tc$draw(hegel::gs_integers())",
  '    skip("not today")',
  "  }, seed = 1)",
  "})",
  'test_that("after a skip", {',
  "  hegel::hegel_test(function(tc) tc$draw(hegel::gs_integers()), seed = 1)",
  "})"
)
summary <- as.data.frame(results)
rownames(summary) <- summary$test
conditions <- function(name) results[[which(summary$test == name)]]$results

test_that("a run counts as one expectation", {
  expect_equal(summary["mixed", "nb"], 2)
  expect_equal(summary["mixed", "failed"], 0)
})

test_that("a failed expectation is a failure on its own line, and the test carries on", {
  expect_equal(summary["failure", "failed"], 1)
  expect_false(summary["failure", "error"])
  expect_equal(summary["failure", "nb"], 2)
  failure <- conditions("failure")[[1]]
  expect_match(conditionMessage(failure), "x <- 5L", fixed = TRUE)
  expect_equal(as.integer(failure$srcref)[[1]], 13L)
})

test_that("any other error is an error", {
  expect_true(summary["error", "error"])
  expect_equal(summary["error", "failed"], 0)
  expect_equal(as.integer(conditions("error")[[1]]$srcref)[[1]], 20L)
})

test_that("skip() skips the test, and the next one still works", {
  expect_true(summary["skip", "skipped"])
  expect_false(summary["after a skip", "skipped"])
  expect_equal(summary["after a skip", "nb"], 1)
})

test_that("testthat's tools work around and inside a run", {
  prop <- function(tc) {
    tc$draw(gs_integers())
    expect_true(FALSE)
  }
  expect_error(hegel_test(prop, seed = 1), "draw_1 <- 0L", fixed = TRUE)
  expect_failure(hegel_test(prop, seed = 1))
  expect_warning(
    hegel_test(
      function(tc) {
        tc$draw(gs_integers())
        warning("careful")
      },
      seed = 1
    ),
    "careful"
  )
  # An expectation the property handles itself isn't a failure.
  hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      expect_error(stop("inner"), "inner")
    },
    seed = 1
  )
})

test_that("mocked bindings apply inside a run", {
  local_mocked_bindings(engine_version = function() "mocked")
  hegel_test(
    function(tc) {
      tc$draw(gs_integers())
      expect_equal(engine_version(), "mocked")
    },
    seed = 1
  )
})

test_that("settings come from hegel.toml in a folder above", {
  skip_on_cran()
  # The engine reads the file once per session, so this needs a new one.
  root <- tempfile()
  dir.create(file.path(root, "tests"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE))
  writeLines(
    c("[profiles.mine]", "test_cases = 17"),
    file.path(root, "hegel.toml")
  )
  script <- file.path(root, "count.R")
  writeLines(
    c(
      sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
      sprintf("setwd(%s)", deparse(file.path(root, "tests"))),
      "count <- function(...) {",
      "  n <- 0",
      "  hegel::hegel_test(function(tc) {",
      "    n <<- n + 1",
      "    tc$draw(hegel::gs_integers())",
      "  }, profile = 'mine', ...)",
      "  n",
      "}",
      "cat(count(), count(test_cases = 5))"
    ),
    script
  )
  out <- system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(script),
    stdout = TRUE
  )
  expect_identical(out[[length(out)]], "17 5")
})

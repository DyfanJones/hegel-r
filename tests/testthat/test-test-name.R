# Run a test file in a session of its own, and return what each run was called. The run
# logs are where the engine says so.
names_in <- function(
  lines,
  runner = "testthat::test_file(file, reporter = 'silent')"
) {
  skip_on_cran()
  dir <- tempfile("names")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  file <- file.path(dir, "test-example.R")
  writeLines(lines, file)
  code <- sprintf(
    ".libPaths(%s); library(hegel); file <- %s; %s",
    paste(deparse(.libPaths()), collapse = ""),
    deparse(normalizePath(file, "/")),
    runner
  )
  script <- file.path(dir, "run.R")
  writeLines(code, script)
  out <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    env = c(
      paste0("HEGEL_OBSERVABILITY=", shQuote(file.path(dir, "logs"))),
      "R_KEEP_PKG_SOURCE=yes"
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  logs <- list.files(file.path(dir, "logs"), "testcases", full.names = TRUE)
  if (!length(logs)) {
    stop("There were no logs. The output was:\n", paste(out, collapse = "\n"))
  }
  found <- unlist(lapply(logs, readLines, encoding = "UTF-8"))
  unique(sub('.*"property":"([^"]*)".*', "\\1", found))
}

test_that("runs are named after the test they are in", {
  skip_on_os("windows")
  expect_identical(
    names_in(c(
      "library(testthat)",
      "check <- function() hegel_test(function(tc) 1, test_cases = 1)",
      "test_that('one', {",
      "  hegel_test(function(tc) 1, test_cases = 1)",
      "  check()",
      "})",
      "describe('a stack', {",
      "  it('is empty', check())",
      "  it('grows', check())",
      "})"
    )),
    paste0(
      "test-example.R::",
      c("one", "one #2", "a stack: is empty", "a stack: grows")
    )
  )
})

test_that("runs outside testthat are named after their function, or their line", {
  skip_on_os("windows")
  expect_identical(
    names_in(
      c(
        "test_sort <- function() {",
        "  hegel_test(function(tc) 1, test_cases = 1)",
        "}",
        "test_sort()",
        "{",
        "  hegel_test(function(tc) 1, test_cases = 1)",
        "}"
      ),
      "source(file, keep.source = TRUE)"
    ),
    paste0("test-example.R::", c("test_sort", "line 6"))
  )
})

# Several runs in one test, as in a loop.
test_that("fixed inputs differ from one test to another", {
  inputs <- function() {
    out <- integer()
    hegel_test(
      function(tc) out <<- c(out, tc$draw(gs_integers())),
      derandomize = TRUE
    )
    out
  }
  expect_false(identical(inputs(), inputs()))
})

test_that("failures are saved without giving a key", {
  dir <- tempfile("database")
  on.exit(unlink(dir, recursive = TRUE))
  try(
    hegel_test(
      function(tc) stopifnot(tc$draw(gs_integers()) < 1000),
      database = dir
    ),
    silent = TRUE
  )
  expect_gt(length(list.files(dir, recursive = TRUE)), 0)
})

test_that("there is a warning if a test without a name can't save failures", {
  handle <- resolve_settings(hegel_settings(database = tempfile()))
  settings <- function(...) hegel_settings(database = tempfile(), ...)
  local_mocked_bindings(find_test = function() NULL)
  expect_warning(name_test(handle, settings()), "has no name")
  expect_no_warning(name_test(handle, settings(database_key = "a")))
  expect_no_warning(name_test(handle, hegel_settings()))
  expect_no_warning(name_test(handle, hegel_settings(database = "disabled")))
})

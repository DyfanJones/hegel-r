#' Settings for a run
#'
#' Hegel's engine works out the settings. It starts from a profile, then applies
#' `hegel.toml` and the `HEGEL_*` environment variables, and finally anything
#' given here. Arguments left as `NULL` keep the engine's value. The names and
#' values are the same as in `hegel.toml`. Hegel's
#' [settings reference](https://hegel.readthedocs.io/en/latest/reference/settings.html)
#' has the details, with examples in Python.
#'
#' On a CI server the engine uses its `ci` profile, where inputs are the same on
#' every run. Elsewhere they are different each time.
#'
#' @section A `hegel.toml` file:
#' To change settings for a whole package, put `hegel.toml` in `tests/testthat`:
#'
#' ```toml
#' [profiles.development]
#' test_cases = 200
#'
#' [profiles.ci]
#' test_cases = 50
#' ```
#'
#' Hegel looks in the working directory and then in each folder above it, and
#' reads the file once per session.
#'
#' @section Differences in R:
#' CRAN has rules that Hegel's defaults would break, so:
#' * Failures are only saved between runs if you set `database`. Hegel's default
#'   is to write to `.hegel` in the working directory.
#' * Inputs are also fixed under `R CMD check`, unless `NOT_CRAN` is `true`.
#'
#' @param test_cases Number of test cases to run. The engine's default is 100.
#' @param seed A whole number to get the same inputs every time, or `"none"`.
#'   Use a string for seeds above 2^53.
#' @param derandomize If `TRUE`, use the same inputs on every run.
#' @param database Where to save failures so that later runs try them first: a
#'   path, `"default"` or `"disabled"`.
#' @param database_key A name for this test, which must not change between runs.
#'   Failures are saved under it, and it decides the inputs when `derandomize` is
#'   `TRUE`. By default, it is made from the test file and the description in
#'   `test_that()`, so you rarely need to set it. Several runs in one test are
#'   numbered in order.
#' @param verbosity `"quiet"`, `"normal"`, `"verbose"` or `"debug"`.
#' @param phases Which phases to run: any of `"explicit"`, `"reuse"`,
#'   `"generate"`, `"target"` and `"shrink"`.
#' @param suppress_health_check Health checks to turn off: `"all"`, or any of
#'   `"filter_too_much"`, `"too_slow"`, `"test_cases_too_large"` and
#'   `"large_initial_test_case"`.
#' @param report_multiple_failures If `TRUE`, keep looking after the first
#'   failure and report each distinct one. This runs the test many more times.
#' @param stop_on_first_failure If `FALSE`, use all of `test_cases` before
#'   reporting a failure.
#' @param show_statistics If `TRUE`, print a summary of the run, including
#'   anything recorded with `tc$event()`.
#' @param print_blob If `TRUE`, failures include a code to reproduce them.
#' @param nondeterminism_strictness What to do when a test gives different
#'   results for the same input: `"quiet"`, `"warn"` or `"error"`.
#' @param backend `"default"` or `"urandom"`.
#' @param unbounded_choices If `TRUE`, remove the limit on how much data a test
#'   case can draw.
#' @param profile Name of the profile to start from. `NULL` uses the default.
#' @return An object of class `hegel_settings`.
#' @export
#' @examples
#' hegel_settings(test_cases = 500, seed = 1)
hegel_settings <- function(
  test_cases = NULL,
  seed = NULL,
  derandomize = NULL,
  database = NULL,
  database_key = NULL,
  verbosity = NULL,
  phases = NULL,
  suppress_health_check = NULL,
  report_multiple_failures = NULL,
  stop_on_first_failure = NULL,
  show_statistics = NULL,
  print_blob = NULL,
  nondeterminism_strictness = NULL,
  backend = NULL,
  unbounded_choices = NULL,
  profile = NULL
) {
  values <- mget(setdiff(names(formals()), "profile"))
  values <- values[!vapply(values, is.null, NA)]
  values <- vapply(names(values), function(n) setting_text(values[[n]], n), "")
  if (!is.null(profile)) {
    check_string(profile, "profile")
  }
  out <- list(values = values, profile = profile)
  class(out) <- "hegel_settings"
  # Check the values now, not when a test runs.
  resolve_settings(out)
  out
}

#' @export
print.hegel_settings <- function(x, ...) {
  cat(
    "<hegel_settings>",
    if (!is.null(x$profile)) paste("profile:", x$profile),
    "\n"
  )
  if (length(x$values)) {
    cat(paste0("  ", names(x$values), " = ", x$values), sep = "\n")
  }
  invisible(x)
}

# The engine takes every setting as text, spelled as in hegel.toml.
setting_text <- function(x, name) {
  if (anyNA(x) || !(is.logical(x) || is.numeric(x) || is.character(x))) {
    invalid_argument("`", name, "` has an invalid value.")
  }
  if (is.logical(x)) {
    return(tolower(as.character(check_flag(x, name))))
  }
  if (is.numeric(x)) {
    if (!is_whole(x)) {
      invalid_argument("`", name, "` must be a whole number.")
    }
    return(format(x, scientific = FALSE, digits = 22L, trim = TRUE))
  }
  paste(x, collapse = ",")
}

update_settings <- function(settings, ...) {
  if (is.null(settings)) {
    return(hegel_settings(...))
  }
  if (!inherits(settings, "hegel_settings")) {
    invalid_argument("`settings` must be made with `hegel_settings()`.")
  }
  if (...length() == 0L) {
    return(settings)
  }
  new <- hegel_settings(...)
  settings$values[names(new$values)] <- new$values
  if (!is.null(new$profile)) {
    settings$profile <- new$profile
  }
  settings
}

resolve_settings <- function(settings) {
  handle <- engine_call(.Call(C_settings_new, settings$profile))
  values <- settings$values
  if (!"database" %in% names(values) && !nzchar(Sys.getenv("HEGEL_DATABASE"))) {
    values[["database"]] <- "disabled"
  }
  if (!any(c("seed", "derandomize") %in% names(values)) && on_cran()) {
    values[["derandomize"]] <- "true"
  }
  for (n in names(values)) {
    engine_call(.Call(C_settings_set, handle, n, values[[n]]))
  }
  handle
}

on_cran <- function() {
  nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_")) &&
    !identical(Sys.getenv("NOT_CRAN"), "true")
}

# Turn an error from the engine about a bad value into our own class.
engine_call <- function(expr) {
  tryCatch(expr, error = function(e) {
    invalid_argument(sub("^libhegel error -?\\d+: ", "", conditionMessage(e)))
  })
}

#' Settings profiles
#'
#' A profile is a named set of settings. Hegel comes with `base`, `development`,
#' `ci` and `workload`, and picks `development` or `ci` for you. You can also
#' define profiles in a `hegel.toml` file.
#'
#' @param name Name of the profile.
#' @param settings Settings from [hegel_settings()].
#' @return `NULL`, invisibly.
#' @name profiles
#' @examples
#' register_profile("thorough", hegel_settings(test_cases = 10000))
#' hegel_settings(profile = "thorough")
NULL

#' @rdname profiles
#' @export
register_profile <- function(name, settings) {
  handle <- resolve_settings(update_settings(settings))
  engine_call(.Call(C_register_profile, check_string(name, "name"), handle))
  invisible()
}

#' @rdname profiles
#' @export
set_default_profile <- function(name) {
  engine_call(.Call(C_set_default_profile, check_string(name, "name")))
  invisible()
}

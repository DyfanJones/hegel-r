#' Run a property-based test
#'
#' Calls `test_fn` many times with a [test case][test_case]. The function draws
#' values from it and checks something that should hold for all of them. If it
#' fails, Hegel shrinks the values to the smallest ones that still fail, and shows
#' those together with your test's own error.
#'
#' Any error is a failure, which includes testthat's `expect_*()` functions and
#' `stopifnot()`. Ending with something that is `FALSE`, such as `x > 5`, is a failure too,
#' as it is easy to forget `stopifnot()`. Use `invisible()` if it isn't one. Any other value
#' is ignored.
#'
#' Inside `test_that()`, a run counts as one expectation however many test cases
#' it had. Anywhere else, a failure is an ordinary error.
#'
#' @section Reproducing a failure:
#' A failure ends with a code. Pass it as `reproduce_failure` to run just that
#' test case again while you fix it. If it no longer fails you get an error, as a
#' reminder to remove it. To keep a case for good, use `explicit_test_cases`.
#'
#' @section Random numbers:
#' R's random numbers are reset before each test case, so a test that uses
#' `runif()` or `sample()` gets the same numbers each time and can be shrunk. To choose
#' the numbers, call `set.seed()` in the test. To try different ones in each test case, see
#' [gs_seeds()]. Your session's random state is restored afterwards.
#'
#' @param test_fn A function whose first argument is a test case.
#' @param ... Settings, passed to [hegel_settings()]. They take priority over
#'   `settings`.
#' @param settings Settings from [hegel_settings()].
#' @param reproduce_failure One or more codes from earlier failures.
#' @param explicit_test_cases A list of test cases to run first. Each is a list of
#'   values, given to draws by name, or in order if they aren't named.
#' @return `NULL`, invisibly.
#' @seealso [hegel_stateful()] for testing a sequence of actions.
#' @export
#' @examples
#' hegel_test(function(tc) {
#'   x <- tc$draw(gs_vectors(gs_integers()))
#'   stopifnot(identical(rev(rev(x)), x))
#' })
#'
#' # A bug: unique() drops duplicates
#' my_sort <- function(x) sort(unique(x))
#' try(hegel_test(function(tc) {
#'   x <- tc$draw(gs_vectors(gs_integers()))
#'   stopifnot(length(my_sort(x)) == length(x))
#' }))
#'
#' # Always try a case you know is tricky
#' hegel_test(
#'   function(tc) {
#'     x <- tc$draw(gs_vectors(gs_integers()))
#'     stopifnot(length(sort(x)) == length(x))
#'   },
#'   test_cases = 200,
#'   explicit_test_cases = list(list(x = integer()))
#' )
hegel_test <- function(
  test_fn,
  ...,
  settings = NULL,
  reproduce_failure = NULL,
  explicit_test_cases = list()
) {
  if (!is.function(test_fn)) {
    invalid_argument("`test_fn` must be a function.")
  }
  if (length(formals(args(test_fn))) == 0L) {
    invalid_argument(
      "`test_fn` must take a test case as its first argument, as in `function(tc)`."
    )
  }
  run_property(
    test_fn,
    update_settings(settings, ...),
    reproduce_failure,
    explicit_test_cases,
    "hegel_test"
  )
}

# `caller` is the function that the user called.
run_property <- function(
  test_fn,
  settings,
  reproduce_failure,
  explicit_test_cases,
  caller
) {
  if (!is.null(reproduce_failure) && !is_text(reproduce_failure)) {
    invalid_argument("`reproduce_failure` must be one or more strings.")
  }
  handle <- resolve_settings(settings)
  name_test(handle, settings)
  resolved <- .Call(C_settings_get, handle)
  local_rng()

  failures <- list()
  if (is.null(reproduce_failure)) {
    if (resolved$explicit_phase) {
      failures <- run_explicit(
        test_fn,
        explicit_test_cases,
        resolved$report_multiple_failures
      )
    }
    if (length(failures) == 0L || resolved$report_multiple_failures) {
      found <- run_engine(
        test_fn,
        handle,
        NULL,
        if (resolved$print_blob) caller
      )
      new <- setdiff(names(found), names(failures))
      failures[new] <- found[new]
    }
  } else {
    for (blob in reproduce_failure) {
      found <- run_engine(test_fn, handle, blob)
      failures[names(found)] <- found
    }
    if (length(failures) == 0L) {
      hegel_error(
        paste0(
          "`reproduce_failure` did not give a failure. If you have fixed the bug, remove it.\n",
          "Otherwise the test, its generators or the version of Hegel have changed."
        ),
        "hegel_did_not_reproduce"
      )
    }
  }
  signal_expectation(
    if (length(failures)) {
      combine_failures(failures)
    } else {
      new_expectation("success", "The property held.")
    }
  )
  invisible()
}

# `caller` is for the reproduce code. NULL leaves it out.
run_engine <- function(test_fn, settings, blob, caller = NULL) {
  run <- engine_call(.Call(C_run_start, settings, blob))
  draws <- find_draws(test_fn)
  tc <- new_test_case(draws)
  # Also for interrupts and skip().
  on.exit({
    .Call(C_run_free, run)
    tc$handle <- NULL
  })
  conditions <- list()
  cases <- 0L
  runner <- new_runner(test_fn)

  runner$with_handlers({
    while (.Call(C_next_case, run, tc)) {
      cases <- cases + 1L
      reset_test_case(tc, draws)
      result <- runner$run(tc)
      failure <- NULL
      if (result$status == STATUS_FAILED) {
        remember_failure(tc, result)
        message <- conditionMessage(result$condition)
        failure <- c(result$origin, one_line(message), message)
        failure[!nzchar(failure)] <- "error"
        # The last one of each origin is the smallest.
        if (tc$wants_output) conditions[[result$origin]] <- result$condition
      }
      text <- .Call(C_case_done, tc$handle, result$status, failure)
      if (!is.null(text)) cat(text)
    }
  })
  result <- .Call(C_run_result, run)
  text <- .Call(C_take_output)
  if (!is.null(text)) {
    cat(text)
  }
  runner$raise_warnings()

  if (result$status == "error") {
    stop_run_error(result)
  }
  if (cases == 1L && !length(result$origin) && is.null(blob) && used_rng()) {
    warn_ran_once(settings)
  }
  out <- lapply(seq_along(result$origin), function(i) {
    list(
      condition = conditions[[result$origin[[i]]]],
      before = if (!is.na(result$output[[i]])) {
        sub("\n+$", "", result$output[[i]])
      },
      after = c(
        if (!is.na(result$caveat[[i]])) paste("note:", result$caveat[[i]]),
        if (!is.null(caller) && !is.na(result$blob[[i]])) {
          how_to_reproduce(caller, result$blob[[i]])
        }
      )
    )
  })
  names(out) <- result$origin
  # There may be no condition if the run is quiet.
  out[!vapply(out, function(f) is.null(f$condition), NA)]
}

how_to_reproduce <- function(caller, blob) {
  sprintf(
    "\nTo reproduce this failure, add this argument to %s():\n    reproduce_failure = \"%s\"",
    caller,
    blob
  )
}

# Hegel stops after one test case if nothing varies, which is easy to miss in a test that
# uses R's random numbers.
warn_ran_once <- function(settings) {
  if (.Call(C_settings_get, settings)$test_cases <= 1) {
    return()
  }
  warning(
    "This test only ran once, as it doesn't draw anything that can vary. ",
    "R's random numbers are the same in every test case. To vary them, start the test ",
    "with `set.seed(tc$draw(gs_seeds()))`, or draw them with a generator such as ",
    "`gs_normal()`.",
    call. = FALSE
  )
}

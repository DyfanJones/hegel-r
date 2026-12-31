# Runs the test function, and turns what happens into a status. Handlers are slow to set up,
# so with_handlers() goes around all the test cases, and a failure leaves run() by `leave`.
new_runner <- function(test_fn) {
  leave <- NULL
  warnings <- list()

  run <- function(tc) {
    result <- NULL
    delayedAssign("throw", return(result))
    leave <<- function(value) {
      result <<- value
      throw
    }
    reset_rng()
    check_not_false(withVisible(test_fn(tc)), "The test")
    leave <<- NULL
    case_passed
  }

  handle_error <- function(e) {
    # An error of our own.
    if (is.null(leave)) {
      return()
    }
    result <- if (inherits(e, "hegel_known_failure")) {
      e$result
    } else if (inherits(e, "hegel_stop_test")) {
      list(status = STATUS_OVERRUN)
    } else if (inherits(e, "hegel_assume_failed")) {
      list(status = STATUS_INVALID)
    } else if (
      inherits(e, "hegel_invalid_argument") ||
        startsWith(conditionMessage(e), "libhegel error ")
    ) {
      # A mistake in how hegel is used, not a failure of the property.
      return()
    } else {
      calls <- sys.calls()
      # The line that testthat reports.
      if (is.list(e) && is.null(e$srcref)) {
        e$srcref <- failure_srcref(calls)
      }
      list(
        status = STATUS_FAILED,
        condition = e,
        origin = failure_origin(e, calls)
      )
    }
    jump <- leave
    leave <<- NULL
    jump(result)
  }

  handle_warning <- function(w) {
    # Keep one of each.
    key <- paste0("w", conditionMessage(w))
    if (is.null(warnings[[key]])) {
      warnings[[key]] <<- w
    }
    if (!is.null(findRestart("muffleWarning", w))) {
      invokeRestart("muffleWarning")
    }
  }

  list(
    run = run,
    with_handlers = function(expr) {
      withCallingHandlers(
        expr,
        # So that testthat doesn't count every test case.
        expectation_success = muffle_expectation,
        warning = handle_warning,
        error = handle_error
      )
    },
    raise_warnings = function() {
      for (w in warnings) {
        warning(w)
      }
    }
  )
}

case_passed <- list(status = STATUS_VALID)

# `x > 5` as the last line looks like a check, but would do nothing. It has to be visible, as
# `x <- FALSE` and expect_false() give an invisible FALSE.
check_not_false <- function(result, what) {
  if (!result$visible || !isFALSE(result$value)) {
    return()
  }
  message <- paste0(
    what,
    " returned `FALSE`. To check something, use `stopifnot()` or an `expect_*()` ",
    "function. If this isn't a failure, use `invisible()`."
  )
  stop(structure(
    class = c("hegel_returned_false", "error", "condition"),
    list(message = message, call = NULL, origin = what)
  ))
}

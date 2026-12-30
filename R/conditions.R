# hegel_status_t in src/hegel.h.
STATUS_VALID <- 0L
STATUS_INVALID <- 1L
STATUS_OVERRUN <- 2L
STATUS_FAILED <- 3L

# Ends a test case, or part of one, without the test having failed.
#   hegel_stop_test       the engine ran out of choices
#   hegel_assume_failed   the case was rejected
#   hegel_retry           see gs_recursive()
#   hegel_known_failure   see repeat_failure()
case_signal <- function(class, ...) {
  out <- list(
    message = "The test case has ended. Let this condition through.",
    call = NULL,
    ...
  )
  class(out) <- c(class, "hegel_case_signal", "error", "condition")
  out
}

# The bridge returns NULL when the engine wants the test case to stop, and a
# symbol when it rejected the test case.
or_stop <- function(x) {
  if (is.null(x)) {
    stop(case_signal("hegel_stop_test"))
  }
  if (is.symbol(x)) {
    stop(case_signal("hegel_assume_failed"))
  }
  x
}

hegel_error <- function(message, class) {
  out <- list(message = message, call = NULL)
  class(out) <- c(class, "hegel_error", "error", "condition")
  stop(out)
}

invalid_argument <- function(...) {
  hegel_error(paste0(...), "hegel_invalid_argument")
}

# Report an outcome as testthat does, without depending on it. test_that() knows the
# class, and elsewhere a failure is an ordinary error.
signal_expectation <- function(exp) {
  withRestarts(
    if (inherits(exp, "error")) stop(exp) else signalCondition(exp),
    muffle_expectation = function(e) NULL,
    # The name used before testthat 3.3.0.
    continue_test = function(e) NULL
  )
}

new_expectation <- function(type, message, class = NULL) {
  out <- list(message = message, call = NULL, srcref = NULL, trace = NULL)
  # testthat reads the outcome from the first class.
  class(out) <- c(
    paste0("expectation_", type),
    "expectation",
    class,
    if (type == "failure") "error",
    "condition"
  )
  out
}

muffle_expectation <- function(e) {
  for (name in c("muffle_expectation", "continue_test")) {
    if (!is.null(findRestart(name, e))) invokeRestart(name)
  }
}

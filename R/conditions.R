# Signals that end a test case without the property having failed.
# `stop_case`: the engine ran out of choices. `discard_case`: assume() was FALSE.
case_signal <- function(class) {
  structure(
    class = c(class, "hegel_case_signal", "error", "condition"),
    list(
      message = "This function only works inside a property being checked by hegel.",
      call = NULL
    )
  )
}

stop_case <- function() stop(case_signal("hegel_stop_case"))

# The bridge returns NULL when the engine wants the test case to stop.
or_stop <- function(x) if (is.null(x)) stop_case() else x

# Report an outcome the way testthat's expectations do, without depending on
# testthat: test_that() recognises the class, and elsewhere a failure is an
# ordinary error.
signal_expectation <- function(type, message) {
  exp <- structure(
    # testthat reads the outcome from the first class.
    class = c(
      paste0("expectation_", type),
      "expectation",
      if (type == "failure") c("hegel_falsified", "error"),
      "condition"
    ),
    list(message = message, call = NULL, srcref = NULL, trace = NULL)
  )
  withRestarts(
    if (type == "failure") stop(exp) else signalCondition(exp),
    muffle_expectation = function(e) NULL,
    # The name used before testthat 3.3.0.
    continue_test = function(e) NULL
  )
}

muffle_expectation <- function(e) {
  for (name in c("muffle_expectation", "continue_test")) {
    if (!is.null(findRestart(name, e))) invokeRestart(name)
  }
}

#' Discard test cases that don't meet a precondition
#'
#' Use it inside a property for conditions that are hard to build into a
#' generator. If too many cases are discarded the check errors, so prefer a
#' generator that only makes valid inputs.
#'
#' @param condition `TRUE` to carry on, `FALSE` to discard this test case.
#' @return `NULL`, invisibly.
#' @export
#' @examples
#' check_property(
#'   function(x, y) {
#'     assume(y != 0)
#'     stopifnot(all.equal((x / y) * y, x))
#'   },
#'   x = gen_integer(-100, 100),
#'   y = gen_integer(-100, 100)
#' )
assume <- function(condition) {
  if (!is.logical(condition) || length(condition) != 1L || is.na(condition)) {
    stop("`condition` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!condition) stop(case_signal("hegel_discard_case"))
  invisible()
}

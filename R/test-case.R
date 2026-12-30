#' The test case
#'
#' Your test function receives a test case, usually called `tc`. Use it to draw
#' values and to tell Hegel about the test. It only works while the test function
#' is running.
#'
#' @section Methods:
#' \describe{
#'   \item{`tc$draw(generator, name = NULL)`}{Draw a value from a generator. If
#'     the test fails, the value is shown as `name <- value`. The name comes from
#'     the variable you assign it to. If the draw can happen more than once, such
#'     as in a loop, or you give a name yourself, it is numbered: `x_1`, `x_2`.
#'     Draws that aren't assigned are `draw_1`, `draw_2`.}
#'   \item{`tc$draw_silent(generator)`}{Draw a value without showing it.}
#'   \item{`tc$assume(condition)`}{Discard this test case unless `condition` is
#'     `TRUE`. If you discard too many, the run stops with an error, so prefer a
#'     generator that only makes valid values.}
#'   \item{`tc$reject()`}{Discard this test case.}
#'   \item{`tc$note(message)`}{Add a message to the output for a failure.}
#'   \item{`tc$target(score, label = "")`}{Ask Hegel to look for inputs that make
#'     `score` larger.}
#'   \item{`tc$event(label)`, `tc$event_value(label, value)`}{Record something
#'     for the summary shown with `show_statistics = TRUE`.}
#' }
#'
#' @name test_case
#' @examples
#' hegel_test(function(tc) {
#'   x <- tc$draw(gs_integers(-100, 100))
#'   y <- tc$draw(gs_integers(-100, 100))
#'   tc$assume(y != 0)
#'   tc$note(paste("ratio:", x / y))
#'   stopifnot(all.equal((x / y) * y, x))
#' })
NULL

# One object serves a whole run, as making its functions for every test case is
# slow. For each case, C_next_case() sets `handle` and `wants_output`, and
# reset_test_case() clears the rest:
#   depth                 how many draws are in progress. Only the outermost is shown.
#   draws                 draws found in the test's source
#   taken, counts, used   names of draws so far. See display_name().
#   indent                put before each line of output
#   drew, path, known, varies   for repeated failures. See repeat_failure().
new_test_case <- function(draws = NULL, explicit = NULL) {
  state <- new.env(parent = emptyenv())
  tc <- new.env(parent = emptyenv())
  tc$state <- state
  state$known <- new.env(parent = emptyenv())
  state$varies <- FALSE
  tc$handle <- NULL
  # Explicit test cases have no engine to say so.
  tc$wants_output <- !is.null(explicit)

  add_note <- function(text) {
    if (nzchar(state$indent)) {
      text <- paste0(
        state$indent,
        gsub("\n", paste0("\n", state$indent), text, fixed = TRUE)
      )
    }
    if (is.null(explicit)) {
      .Call(C_note, tc$handle, enc2utf8(text))
    } else {
      explicit$note(text)
    }
  }

  tc$draw <- function(generator, name = NULL) {
    if (!inherits(generator, "hegel_generator")) {
      check_generator(generator, "generator")
    }
    if (state$depth > 0L) {
      return(draw_in_span(tc, generator))
    }
    state$drew <- TRUE
    draw <- if (tc$wants_output) {
      if (is.null(name)) {
        find_draw_name(state$draws, state, sys.call())
      } else {
        list(name = check_string(name, "name"), repeatable = TRUE)
      }
    }
    if (is.null(explicit)) {
      state$depth <- 1L
      on.exit(state$depth <- 0L)
      value <- draw_in_span(tc, generator)
    } else {
      value <- explicit$take(draw$name)
    }
    if (!is.null(draw)) {
      add_note(paste0(
        display_name(state, draw),
        " <- ",
        format_value(value),
        if (!is.null(draw$used_for)) paste0("  # used for ", draw$used_for)
      ))
    }
    value
  }
  tc$draw_silent <- function(generator) {
    check_generator(generator, "generator")
    if (!is.null(explicit)) {
      invalid_argument(
        "`draw_silent()` can't be used with explicit test cases."
      )
    }
    state$drew <- TRUE
    draw_in_span(tc, generator)
  }
  tc$assume <- function(condition) {
    if (!check_flag(condition, "condition")) {
      tc$reject()
    }
    invisible()
  }
  tc$reject <- function() {
    if (!is.null(explicit)) {
      invalid_argument("Explicit test cases must not be rejected.")
    }
    stop(case_signal("hegel_assume_failed"))
  }
  tc$note <- function(message) {
    # Nothing to do unless this case is going to be shown.
    if (tc$wants_output) {
      add_note(paste(as.character(message), collapse = "\n"))
    }
    invisible()
  }
  tc$target <- function(score, label = "") {
    score <- check_number(score, "score")
    check_string(label, "label")
    if (is.null(explicit)) {
      .Call(C_target, tc$handle, score, label)
    }
    invisible()
  }
  tc$event <- function(label) {
    check_string(label, "label")
    if (is.null(explicit)) {
      .Call(C_event, tc$handle, label, NULL)
    }
    invisible()
  }
  tc$event_value <- function(label, value) {
    check_string(label, "label")
    value <- check_number(value, "value")
    if (is.null(explicit)) {
      .Call(C_event, tc$handle, label, value)
    }
    invisible()
  }

  class(tc) <- "hegel_test_case"
  lockEnvironment(tc)
  for (name in setdiff(ls(tc), c("handle", "wants_output"))) {
    lockBinding(name, tc)
  }
  reset_test_case(tc, draws)
  tc
}

reset_test_case <- function(tc, draws) {
  state <- tc$state
  state$depth <- 0L
  state$drew <- FALSE
  state$path <- NULL
  # Names are only used when a case is shown.
  if (tc$wants_output) scope_draws(tc, draws)
}

# Start naming draws afresh, for the function that these draws are from.
scope_draws <- function(tc, draws, indent = "") {
  if (!tc$wants_output) {
    return()
  }
  state <- tc$state
  state$draws <- draws
  state$indent <- indent
  state$taken <- character()
  state$counts <- integer()
  state$used <- integer(length(draws))
}

#' @export
print.hegel_test_case <- function(x, ...) {
  cat("<hegel_test_case>\n")
  invisible(x)
}

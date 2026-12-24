#' Run a property-based test
#'
#' Calls `test_fn` many times with a [test case][test_case]. The function draws
#' values from it and checks something that should hold for all of them. If it
#' fails, Hegel shrinks the values to the smallest ones that still fail, and shows
#' those together with your test's own error.
#'
#' Any error is a failure, which includes testthat's `expect_*()` functions and
#' `stopifnot()`. The return value of `test_fn` is ignored.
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
#' `runif()` or `sample()` gets the same numbers each time and can be shrunk. Your
#' session's random state is restored afterwards.
#'
#' @param test_fn A function whose first argument is a test case.
#' @param ... Settings, passed to [hegel_settings()]. They take priority over
#'   `settings`.
#' @param settings Settings from [hegel_settings()].
#' @param reproduce_failure One or more codes from earlier failures.
#' @param explicit_test_cases A list of test cases to run first. Each is a list of
#'   values, given to draws by name, or in order if they aren't named.
#' @return `NULL`, invisibly.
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
hegel_test <- function(test_fn, ..., settings = NULL, reproduce_failure = NULL,
                       explicit_test_cases = list()) {
  if (!is.function(test_fn)) invalid_argument("`test_fn` must be a function.")
  if (length(formals(args(test_fn))) == 0L) {
    invalid_argument("`test_fn` must take a test case as its first argument, as in `function(tc)`.")
  }
  if (!is.null(reproduce_failure) &&
        (!is.character(reproduce_failure) || !length(reproduce_failure) || anyNA(reproduce_failure))) {
    invalid_argument("`reproduce_failure` must be one or more strings.")
  }
  handle <- resolve_settings(update_settings(settings, ...))
  resolved <- .Call(C_settings_get, handle)
  local_rng()

  # A failure is a list of the condition and the lines that describe it.
  failures <- list()
  if (is.null(reproduce_failure)) {
    if (resolved$explicit_phase) {
      failures <- run_explicit(test_fn, explicit_test_cases, resolved$report_multiple_failures)
    }
    if (length(failures) == 0L || resolved$report_multiple_failures) {
      found <- run_engine(test_fn, handle, NULL, resolved$print_blob)
      failures[setdiff(names(found), names(failures))] <- found[setdiff(names(found), names(failures))]
    }
  } else {
    for (blob in reproduce_failure) {
      found <- run_engine(test_fn, handle, blob, FALSE)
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
    if (length(failures)) combine_failures(failures)
    else new_expectation("success", "The property held.")
  )
  invisible()
}

run_engine <- function(test_fn, settings, blob, print_blob) {
  run <- engine_call(.Call(C_run_start, settings, blob))
  draws <- find_draws(test_fn)
  tc <- new_test_case(draws)
  # Also covers interrupts and skip(): ends any test case still in flight.
  on.exit({
    .Call(C_run_free, run)
    tc$handle <- NULL
  })
  conditions <- list()
  runner <- new_runner(test_fn)

  runner$with_handlers({
    while (.Call(C_next_case, run, tc)) {
      reset_test_case(tc, length(draws))
      result <- runner$run(tc)
      failure <- NULL
      if (result$status == STATUS_FAILED) {
        message <- conditionMessage(result$condition)
        failure <- c(result$origin, one_line(message), message)
        failure[!nzchar(failure)] <- "error"
        # The last failure of an origin that wants output is its minimal example.
        if (tc$wants_output) conditions[[result$origin]] <- result$condition
      }
      text <- .Call(C_case_done, tc$handle, result$status, failure)
      if (!is.null(text)) cat(text)
    }
  })
  result <- .Call(C_run_result, run)
  text <- .Call(C_take_output)
  if (!is.null(text)) cat(text)
  runner$raise_warnings()

  if (result$status == "error") stop_run_error(result)
  out <- lapply(seq_along(result$origin), function(i) {
    lines <- function(x) if (!is.na(x[[i]])) sub("\n+$", "", x[[i]])
    list(
      condition = conditions[[result$origin[[i]]]],
      before = lines(result$output),
      after = c(
        if (!is.na(result$caveat[[i]])) paste("note:", result$caveat[[i]]),
        if (print_blob && !is.na(result$blob[[i]])) {
          sprintf(
            "\nTo reproduce this failure, add this argument to hegel_test():\n    reproduce_failure = \"%s\"",
            result$blob[[i]]
          )
        }
      )
    )
  })
  names(out) <- result$origin
  # Without output (quiet) a condition may not have been kept.
  out[!vapply(out, function(f) is.null(f$condition), NA)]
}

one_line <- function(x) {
  lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  if (length(lines) > 1L) paste(lines[[1L]], "...") else if (length(lines)) lines else ""
}

# Runs the test function, and turns what happens into a status.
#
# Setting up handlers is slow, so they are set up once, around all the test cases,
# by with_handlers(). When the test function fails, the handler for errors leaves
# run() through `leave`, as base::callCC() does.
new_runner <- function(test_fn) {
  leave <- NULL
  warnings <- list()

  run <- function(tc) {
    result <- throw <- NULL
    delayedAssign("throw", return(result))
    leave <<- function(value) {
      result <<- value
      throw
    }
    reset_rng()
    test_fn(tc)
    leave <<- NULL
    case_passed
  }

  handle_error <- function(e) {
    # Not from the test function.
    if (is.null(leave)) return()
    result <- if (inherits(e, "hegel_stop_test")) {
      list(status = STATUS_OVERRUN)
    } else if (inherits(e, "hegel_assume_failed")) {
      list(status = STATUS_INVALID)
    } else if (inherits(e, "hegel_invalid_argument") ||
                 startsWith(conditionMessage(e), "libhegel error ")) {
      # A mistake in how hegel is used, not a failure of the property. Carry on as
      # an ordinary error.
      return()
    } else {
      calls <- sys.calls()
      # testthat reports this line. Left alone, it gives the call to hegel_test().
      if (is.list(e) && is.null(e$srcref)) e$srcref <- failure_srcref(calls)
      list(status = STATUS_FAILED, condition = e, origin = failure_origin(e, calls))
    }
    jump <- leave
    leave <<- NULL
    jump(result)
  }

  handle_warning <- function(w) {
    # Keep one of each warning, rather than one for every test case.
    key <- paste0("w", conditionMessage(w))
    if (is.null(warnings[[key]])) warnings[[key]] <<- w
    if (!is.null(findRestart("muffleWarning", w))) invokeRestart("muffleWarning")
  }

  list(
    run = run,
    with_handlers = function(expr) {
      withCallingHandlers(
        expr,
        # testthat would otherwise count every test case as an expectation.
        expectation_success = muffle_expectation,
        warning = handle_warning,
        error = handle_error
      )
    },
    raise_warnings = function() for (w in warnings) warning(w)
  )
}

case_passed <- list(status = STATUS_VALID)

# The engine shrinks each distinct bug separately and needs a stable name for
# each. Messages often contain the inputs, so use the failing call in the test's
# body instead: it is the same for every input.
failure_origin <- function(e, calls) {
  where <- NULL
  i <- last_test_frame(calls)
  if (i > 0L && i < length(calls)) where <- calls[[i + 1L]]
  # Errors from primitives go straight to a handler, so the call is on `e`.
  handlers <- c(".handleSimpleError", "h")
  if (is.null(where) || (is.name(where[[1L]]) && as.character(where[[1L]]) %in% handlers)) {
    where <- conditionCall(e)
  }
  text <- if (is.null(where)) "" else paste(deparse(where, nlines = 3L), collapse = " ")
  paste(class(e)[[1L]], "at", substr(enc2utf8(text), 1L, 300L))
}

# Where in the test function that call is, if R kept the source.
failure_srcref <- function(calls) {
  i <- last_test_frame(calls)
  if (i > 0L && i < length(calls)) attr(calls[[i + 1L]], "srcref")
}

# The frame of the user's function: the last call to `test_fn`, after any calls
# that only forward to it (from as_hegel_test() and adorn). 0 if there isn't one.
last_test_frame <- function(calls) {
  is_head <- function(x, test) is.call(x) && test(x[[1L]])
  hits <- which(vapply(calls, is_head, NA, function(h) identical(h, quote(test_fn))))
  if (!length(hits)) return(0L)
  i <- max(hits)
  forwards <- function(h) {
    identical(h, quote(.decorated)) ||
      (is.call(h) && identical(h[[1L]], quote(`$`)) && is.environment(h[[2L]]))
  }
  while (i < length(calls) && is_head(calls[[i + 1L]], forwards)) i <- i + 1L
  i
}

# One failure is the test's own condition, with the details added to its message,
# so its class, call and source location are kept.
combine_failures <- function(failures) {
  text <- vapply(
    failures,
    function(f) paste(c(f$before, conditionMessage(f$condition), f$after), collapse = "\n"),
    ""
  )
  if (length(failures) > 1L) {
    header <- sprintf("Property-based test failed with %d distinct failures.", length(failures))
    return(new_expectation(
      "failure", paste(c(header, text), collapse = "\n\n"), "hegel_multiple_failures"
    ))
  }
  condition <- failures[[1L]]$condition
  condition$message <- text[[1L]]
  # rlang would add these to the message again.
  condition$body <- NULL
  condition$parent <- NULL
  condition$use_cli_format <- NULL
  condition$trace <- trim_trace(condition$trace)
  condition
}

# Drop our own frames from an rlang backtrace, so it starts in the test function.
trim_trace <- function(trace) {
  if (!is.data.frame(trace) || !all(c("call", "parent") %in% names(trace))) return(trace)
  start <- last_test_frame(trace$call)
  if (start == 0L) return(trace)
  # A single frame says no more than the failure itself.
  if (nrow(trace) - start < 2L) return(NULL)
  kept <- trace[seq(start + 1L, nrow(trace)), ]
  kept$parent <- pmax(kept$parent - start, 0L)
  kept
}

# hegel_run_error_kind_t in src/hegel.h.
stop_run_error <- function(result) {
  class <- switch(
    as.character(result$error_kind),
    "1" = "hegel_failed_health_check",
    "2" = , "3" = "hegel_flaky",
    "4" = "hegel_unsatisfiable"
  )
  hegel_error(result$error, c(class, "hegel_run_error"))
}

# Keep R's random numbers fixed for each test case, and restore them when the
# calling function exits.
local_rng <- function(frame = parent.frame()) {
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  restore <- function() {
    if (is.null(old)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  }
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = frame)
  set.seed(1L)
  rng$first <- globalenv()$.Random.seed
}

rng <- new.env(parent = emptyenv())

# Most tests don't use random numbers, and checking is quicker than setting them.
reset_rng <- function() {
  if (!identical(globalenv()$.Random.seed, rng$first)) set.seed(1L)
}

# ---- Explicit test cases -----------------------------------------------------

run_explicit <- function(test_fn, cases, all_failures) {
  if (!is.list(cases) || !all(vapply(cases, is.list, NA))) {
    invalid_argument("`explicit_test_cases` must be a list of lists.")
  }
  draws <- find_draws(test_fn)
  failures <- list()
  runner <- new_runner(test_fn)
  for (values in cases) {
    source <- explicit_source(values)
    result <- runner$with_handlers(runner$run(new_test_case(draws, source)))
    if (result$status == STATUS_FAILED) {
      failures[[result$origin]] <- list(
        condition = result$condition, before = source$notes(), after = NULL
      )
      if (!all_failures) break
    } else {
      source$finish()
    }
  }
  runner$raise_warnings()
  failures
}

explicit_source <- function(values) {
  notes <- character()
  nms <- names(values)
  if (is.null(nms)) nms <- rep("", length(values))
  used <- rep(FALSE, length(values))
  list(
    take = function(name) {
      i <- which(!used & nms == name)
      if (!length(i)) i <- which(!used & nms == "")
      if (!length(i)) invalid_argument("The explicit test case has no value for the draw `", name, "`.")
      used[[i[[1L]]]] <<- TRUE
      values[[i[[1L]]]]
    },
    note = function(text) notes <<- c(notes, text),
    notes = function() notes,
    finish = function() {
      if (!all(used)) {
        left <- nms[!used][[1L]]
        invalid_argument(
          "The explicit test case has a value that was never drawn",
          if (nzchar(left)) paste0(": `", left, "`"), "."
        )
      }
    }
  )
}

# ---- Decorator ---------------------------------------------------------------

#' Turn a function into a Hegel test with a decorator
#'
#' The decorator form of [hegel_test()], for use with the `%@%` operator from the
#' [adorn](https://github.com/DyfanJones/adorn) package. The result is a function
#' that runs the test. Any arguments after the test case are kept, so you can pass
#' them when you call it.
#'
#' @inheritParams hegel_test
#' @return A decorator.
#' @export
#' @examplesIf requireNamespace("adorn", quietly = TRUE)
#' library(adorn)
#'
#' rev_twice <- as_hegel_test(test_cases = 50) %@% function(tc) {
#'   x <- tc$draw(gs_vectors(gs_integers()))
#'   stopifnot(identical(rev(rev(x)), x))
#' }
#'
#' rev_twice()
as_hegel_test <- function(..., settings = NULL, reproduce_failure = NULL,
                          explicit_test_cases = list()) {
  if (!requireNamespace("adorn", quietly = TRUE)) {
    stop(
      "`as_hegel_test()` needs the adorn package. Install it with ",
      "`pak::pak(\"DyfanJones/adorn\")`, or use `hegel_test()`.",
      call. = FALSE
    )
  }
  settings <- update_settings(settings, ...)
  force(reproduce_failure)
  force(explicit_test_cases)
  adorn::decorator(
    function(.decorated) {
      # adorn gives us a stand-in. Names of draws come from the source of the
      # function that was written.
      source <- adorn::undecorate(adorn::decorator_context()$fn)
      if (!is.function(source)) source <- .decorated
      function(...) {
        test <- function(tc) .decorated(tc, ...)
        attr(test, "hegel_source") <- source
        hegel_test(
          test, settings = settings, reproduce_failure = reproduce_failure,
          explicit_test_cases = explicit_test_cases
        )
      }
    },
    name = "as_hegel_test",
    formals = "replace"
  )
}

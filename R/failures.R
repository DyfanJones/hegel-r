# The engine shrinks each distinct bug separately, and needs a name for each that doesn't
# depend on the inputs. Messages often contain those, so use the failing call in the test's
# body instead.
failure_origin <- function(e, calls) {
  where <- NULL
  i <- last_test_frame(calls)
  if (i > 0L && i < length(calls)) {
    where <- calls[[i + 1L]]
  }
  # Errors from primitives go straight to a handler, so the call is on `e`.
  handlers <- c(".handleSimpleError", "h")
  if (
    is.null(where) ||
      (is.name(where[[1L]]) && as.character(where[[1L]]) %in% handlers)
  ) {
    where <- conditionCall(e)
  }
  text <- if (is.null(where)) {
    ""
  } else {
    paste(deparse(where, nlines = 3L), collapse = " ")
  }
  paste(class(e)[[1L]], "at", substr(enc2utf8(text), 1L, 300L))
}

# Where in the test function that call is, if R kept the source.
failure_srcref <- function(calls) {
  i <- last_test_frame(calls)
  if (i > 0L && i < length(calls)) attr(calls[[i + 1L]], "srcref")
}

# The frame of the user's function, which is the last call to `test_fn`. 0 if there
# isn't one.
last_test_frame <- function(calls) {
  is_test <- function(x) is.call(x) && identical(x[[1L]], quote(test_fn))
  hits <- which(vapply(calls, is_test, NA))
  if (length(hits)) max(hits) else 0L
}

# One failure is the test's own condition, with the details added to its message,
# so its class, call and source location are kept.
combine_failures <- function(failures) {
  text <- vapply(
    failures,
    function(f) {
      paste(
        c(f$before, conditionMessage(f$condition), f$after),
        collapse = "\n"
      )
    },
    ""
  )
  if (length(failures) > 1L) {
    header <- sprintf(
      "Property-based test failed with %d distinct failures.",
      length(failures)
    )
    return(new_expectation(
      "failure",
      paste(c(header, text), collapse = "\n\n"),
      "hegel_multiple_failures"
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
  if (!is.data.frame(trace) || !all(c("call", "parent") %in% names(trace))) {
    return(trace)
  }
  start <- last_test_frame(trace$call)
  if (start == 0L) {
    return(trace)
  }
  # A single frame says no more than the failure itself.
  if (nrow(trace) - start < 2L) {
    return(NULL)
  }
  kept <- trace[seq(start + 1L, nrow(trace)), ]
  kept$parent <- pmax(kept$parent - start, 0L)
  kept
}

# hegel_run_error_kind_t in src/hegel.h.
stop_run_error <- function(result) {
  class <- switch(
    as.character(result$error_kind),
    "1" = "hegel_failed_health_check",
    "2" = ,
    "3" = "hegel_flaky",
    "4" = "hegel_unsatisfiable"
  )
  hegel_error(result$error, c(class, "hegel_run_error"))
}

one_line <- function(x) {
  lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  if (length(lines) > 1L) {
    paste(lines[[1L]], "...")
  } else if (length(lines)) {
    lines
  } else {
    ""
  }
}

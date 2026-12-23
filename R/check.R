# hegel_status_t in src/hegel.h.
STATUS_VALID <- 0L
STATUS_INVALID <- 1L
STATUS_OVERRUN <- 2L
STATUS_FAILED <- 3L

check_count <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 1 || x > .Machine$integer.max ||
        x != trunc(x)) {
    stop(sprintf("`%s` must be a positive whole number.", arg), call. = FALSE)
  }
  as.integer(x)
}

check_seed <- function(seed) {
  if (is.null(seed)) return(NULL)
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || abs(seed) > .Machine$integer.max) {
    stop("`.seed` must be NULL or a whole number.", call. = FALSE)
  }
  as.integer(seed)
}

# New random inputs on a developer's machine find new bugs. On CI and CRAN they
# would make an unrelated change look broken, so there the inputs are fixed.
default_seed <- function() {
  seed <- getOption("hegel.seed")
  if (!is.null(seed)) return(seed)
  set <- function(var) tolower(Sys.getenv(var)) %in% c("true", "1", "yes")
  if (set("CI") || !(interactive() || set("NOT_CRAN"))) 1L else NULL
}

#' Check that a property holds for all inputs
#'
#' Calls `.property` with many generated inputs. If a call fails, the inputs are
#' shrunk to the smallest ones that still fail, and those are reported.
#'
#' A property fails if it throws an error, which includes testthat's `expect_*()`
#' functions and `stopifnot()`. Its return value is ignored.
#'
#' Inside `test_that()` the result counts as one expectation, however many cases
#' were run. Anywhere else, a failure is an error.
#'
#' @section Reproducing a failure:
#' A failure message ends with a `.reproduce` code. Pass it back to replay just
#' that failure while you fix it. Codes only work with the same generators and
#' the same [hegel_version()], so to keep an example for good, write it as an
#' ordinary test.
#'
#' @section Randomness:
#' Inputs are different on every run, except on CI and CRAN, where they are
#' fixed so that unrelated changes don't break. Set `.seed` or
#' `options(hegel.seed = )` to choose.
#'
#' R's own random numbers are reset before each case, so a property that uses
#' `runif()` or `sample()` sees the same numbers every time and can be shrunk.
#' Your session's random state is restored afterwards.
#'
#' @param .property A function with one argument for each generator.
#' @param ... Generators, named after the arguments of `.property`.
#' @param .tests Number of cases to try. Shrinking a failure takes extra calls.
#' @param .seed A whole number for the same inputs every time, or `NULL` for new
#'   ones.
#' @param .reproduce A code from an earlier failure.
#' @param .all_failures If `TRUE`, keep looking after the first failure and report
#'   each distinct bug. This can call the property around a thousand more times,
#'   which is slow when it uses `expect_*()` functions.
#' @return `NULL`, invisibly.
#' @export
#' @examples
#' check_property(
#'   function(x) stopifnot(identical(rev(rev(x)), x)),
#'   x = gen_integer(len = c(0, 20), na = TRUE)
#' )
#'
#' # A bug: unique() drops duplicates, so this isn't really sorting
#' my_sort <- function(x) sort(unique(x))
#' try(check_property(
#'   function(x) stopifnot(length(my_sort(x)) == length(x)),
#'   x = gen_integer(len = c(0, 20))
#' ))
check_property <- function(.property, ..., .tests = getOption("hegel.tests", 100),
                           .seed = default_seed(), .reproduce = NULL,
                           .all_failures = FALSE) {
  if (!is.function(.property)) stop("`.property` must be a function.", call. = FALSE)
  gens <- list(...)
  check_gens(gens, .property)
  .tests <- check_count(.tests, ".tests")
  .seed <- check_seed(.seed)
  check_flag(.all_failures, ".all_failures")
  if (!is.null(.reproduce) && !(is.character(.reproduce) && length(.reproduce) == 1L &&
                                  !is.na(.reproduce))) {
    stop("`.reproduce` must be a single string.", call. = FALSE)
  }

  outcome <- run_property(.property, gens, .tests, .seed, .reproduce, .all_failures)

  for (w in outcome$warnings) warning(w)
  if (outcome$status == "error") {
    stop("hegel could not finish checking the property.\n", outcome$error, call. = FALSE)
  }
  if (outcome$status == "failed") {
    signal_expectation("failure", format_failures(outcome))
  } else if (!is.null(.reproduce)) {
    signal_expectation("success", "The failure no longer reproduces.")
    message("`.reproduce` no longer gives a failure. Remove it to check new inputs.")
  } else {
    signal_expectation("success", sprintf("Property held for %d cases.", outcome$valid))
  }
  invisible()
}

check_gens <- function(gens, property) {
  if (length(gens) == 0L) stop("Give at least one generator.", call. = FALSE)
  nms <- names(gens)
  if (is.null(nms) || !all(nzchar(nms)) || anyDuplicated(nms)) {
    stop("Name each generator after an argument of the property.", call. = FALSE)
  }
  for (n in nms) check_generator(gens[[n]], n)
  fmls <- names(formals(args(property)))
  unknown <- if ("..." %in% fmls) character() else setdiff(nms, fmls)
  if (length(unknown)) {
    stop("The property has no argument `", unknown[[1L]], "`.", call. = FALSE)
  }
}

run_property <- function(property, gens, tests, seed, reproduce, all_failures) {
  local_fixed_rng()
  run <- .Call(C_run_start, tests, seed, reproduce, all_failures)
  # Also covers interrupts and skip(): ends any case still in flight.
  on.exit(.Call(C_run_free, run), add = TRUE)

  # Called as `property(x = x)` so error messages show names, not whole values.
  call <- as.call(c(quote(property), arg_symbols(names(gens))))
  valid <- 0L
  failures <- list()
  warnings <- list()

  while (!is.null(tc <- .Call(C_next_case, run))) {
    wanted <- .Call(C_wants_output, tc)
    status <- STATUS_VALID
    origin <- NULL

    # A generator error is a mistake in the test, so it isn't caught.
    args <- tryCatch(
      lapply(gens, function(g) g$draw(tc)),
      hegel_stop_case = function(e) STATUS_OVERRUN,
      hegel_discard_case = function(e) STATUS_INVALID
    )
    if (!is.list(args)) {
      status <- args
    } else {
      set.seed(1L)
      env <- list2env(args, parent = baseenv())
      env$property <- property
      failure <- tryCatch(
        withCallingHandlers(
          {
            eval(call, env)
            NULL
          },
          # testthat would otherwise count every case as an expectation.
          expectation_success = function(e) invokeRestart("continue_test"),
          warning = function(w) {
            key <- conditionMessage(w)
            if (is.null(warnings[[key]]) && nzchar(key)) warnings[[key]] <<- w
            if (!is.null(findRestart("muffleWarning"))) invokeRestart("muffleWarning")
          },
          error = function(e) {
            if (!inherits(e, "hegel_case_signal")) origin <<- failure_origin(e, property, sys.calls())
          }
        ),
        hegel_stop_case = function(e) STATUS_OVERRUN,
        hegel_discard_case = function(e) STATUS_INVALID,
        error = identity
      )
      if (is.integer(failure)) {
        status <- failure
      } else if (!is.null(failure)) {
        status <- STATUS_FAILED
        # The last wanted failure for an origin is its minimal example.
        if (wanted) failures[[origin]] <- list(args = args, error = failure)
      }
    }
    if (status == STATUS_VALID) valid <- valid + 1L
    .Call(C_case_done, tc, status, if (status == STATUS_FAILED) origin)
  }

  result <- .Call(C_run_result, run)
  list(
    status = result$status, error = result$error, valid = valid,
    failures = failures[match(result$origins, names(failures), 0L)],
    blobs = result$blobs, warnings = warnings
  )
}

# as.call() wants list(x = quote(x), y = quote(y)).
arg_symbols <- function(nms) {
  out <- lapply(nms, as.name)
  names(out) <- nms
  out
}

# The engine shrinks each distinct bug separately and needs a stable name for
# each. Messages often contain the inputs, so use the failing call in the
# property's body instead: it is the same for every input.
failure_origin <- function(e, property, calls) {
  where <- NULL
  for (i in rev(seq_along(calls))) {
    if (is.call(calls[[i]]) && identical(calls[[i]][[1L]], quote(property))) {
      where <- if (i < length(calls)) calls[[i + 1L]]
      break
    }
  }
  # Errors from primitives go straight to a handler, so the call is on `e`.
  handlers <- c(".handleSimpleError", "h")
  if (is.null(where) || (is.name(where[[1L]]) && as.character(where[[1L]]) %in% handlers)) {
    where <- conditionCall(e)
  }
  text <- if (is.null(where)) "" else paste(deparse(where, nlines = 3L), collapse = " ")
  paste0(class(e)[[1L]], ": ", substr(enc2utf8(text), 1L, 300L))
}

# Keep R's random numbers fixed for each case, and restore them when the calling
# function exits.
local_fixed_rng <- function(frame = parent.frame()) {
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  restore <- function() {
    if (is.null(old)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  }
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = frame)
}

format_failures <- function(outcome) {
  n <- length(outcome$failures)
  parts <- vapply(seq_len(n), function(i) {
    f <- outcome$failures[[i]]
    blob <- outcome$blobs[[i]]
    paste(
      c(
        if (n > 1L) sprintf("Failure %d of %d:", i, n),
        paste0("  ", names(f$args), " = ", vapply(f$args, format_value, "")),
        "Error:",
        paste0("  ", strsplit(conditionMessage(f$error), "\n", fixed = TRUE)[[1L]]),
        if (!is.na(blob)) sprintf("Replay it with `.reproduce = \"%s\"`.", blob)
      ),
      collapse = "\n"
    )
  }, "")
  paste0("Property failed. Smallest failing input found:\n", paste(parts, collapse = "\n\n"))
}

format_value <- function(x, max_lines = 20L) {
  # Exact digits, so the example can be pasted back into R.
  out <- deparse(x, control = c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17"))
  if (length(out) > max_lines) {
    out <- c(out[seq_len(max_lines)], sprintf("... (%d more lines)", length(out) - max_lines))
  }
  paste(out, collapse = "\n    ")
}

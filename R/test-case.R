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

# `state` is shared by every view of one test case:
#   depth     how many draws are in progress. Only the outermost is printed.
#   names     names used so far, `draws` the names found in the test's source.
new_test_case <- function(handle, wants_output = FALSE, draws = NULL, explicit = NULL) {
  state <- new.env(parent = emptyenv())
  state$depth <- 0L
  state$taken <- character()
  state$counts <- integer()
  state$used <- integer(length(draws))

  tc <- new.env(parent = emptyenv())
  tc$handle <- handle

  draw_as <- function(generator, name_for) {
    check_generator(generator, "generator")
    if (state$depth > 0L) return(draw_in_span(tc, generator))
    if (!is.null(explicit)) {
      name <- name_for()
      value <- explicit$take(name$name)
      name_for <- function() name
    } else {
      state$depth <- 1L
      # Reset on a normal return only: any condition that gets out ends the case,
      # unless the test catches it, and then the engine refuses further draws.
      on.exit(state$depth <- 0L)
      value <- draw_in_span(tc, generator)
    }
    if (wants_output) add_note(paste(display_name(state, name_for()), "<-", format_value(value)))
    value
  }
  add_note <- function(text) {
    if (is.null(explicit)) .Call(C_note, handle, enc2utf8(text)) else explicit$note(text)
  }

  tc$draw <- function(generator, name = NULL) {
    call <- sys.call()
    draw_as(generator, function() {
      if (is.null(name)) find_draw_name(draws, state, call)
      else list(name = check_string(name, "name"), repeatable = TRUE)
    })
  }
  tc$draw_silent <- function(generator) {
    check_generator(generator, "generator")
    if (!is.null(explicit)) invalid_argument("`draw_silent()` can't be used with explicit test cases.")
    draw_in_span(tc, generator)
  }
  tc$assume <- function(condition) {
    if (!check_flag(condition, "condition")) tc$reject()
    invisible()
  }
  tc$reject <- function() {
    if (!is.null(explicit)) invalid_argument("Explicit test cases must not be rejected.")
    stop(case_signal("hegel_assume_failed"))
  }
  tc$note <- function(message) {
    add_note(paste(as.character(message), collapse = "\n"))
    invisible()
  }
  tc$target <- function(score, label = "") {
    score <- check_number(score, "score")
    check_string(label, "label")
    if (is.null(explicit)) .Call(C_target, handle, score, label)
    invisible()
  }
  tc$event <- function(label) {
    check_string(label, "label")
    if (is.null(explicit)) .Call(C_event, handle, label, NULL)
    invisible()
  }
  tc$event_value <- function(label, value) {
    check_string(label, "label")
    value <- check_number(value, "value")
    if (is.null(explicit)) .Call(C_event, handle, label, value)
    invisible()
  }

  class(tc) <- "hegel_test_case"
  lockEnvironment(tc, bindings = TRUE)
  tc
}

#' @export
print.hegel_test_case <- function(x, ...) {
  cat("<hegel_test_case>\n")
  invisible(x)
}

draw_in_span <- function(tc, generator) {
  or_stop(.Call(C_span_start, tc$handle, label_of(generator$name)))
  value <- do_draw(generator, tc)
  or_stop(.Call(C_span_stop, tc$handle, FALSE))
  value
}

# Write a value as R code, so that it can be pasted back into R.
format_value <- function(x) {
  # Our own version for types that deparse() writes as their internals, such as
  # structure(20454, class = "Date"). It is only used if it gives the same value.
  code <- tryCatch(readable_code(x), error = function(e) NULL)
  if (is.null(code)) plain_code(x) else code
}

plain_code <- function(x) {
  control <- c("keepNA", "keepInteger", "niceNames", "showAttributes", "digits17")
  paste(deparse(x, control = control), collapse = "\n  ")
}

readable_code <- function(x) {
  code <- if (identical(class(x), "Date")) {
    sprintf("as.Date(%s)", plain_code(iso_date(as.POSIXlt(x))))
  } else if (identical(class(x), c("POSIXct", "POSIXt")) && is.character(attr(x, "tzone"))) {
    lt <- as.POSIXlt(x)
    time <- sprintf("%s %02d:%02d:%02d", iso_date(lt), lt$hour, lt$min, as.integer(lt$sec))
    time[is.na(x)] <- NA
    sprintf("as.POSIXct(%s, tz = %s)", plain_code(time), plain_code(attr(x, "tzone")))
  } else if (is.factor(x)) {
    sprintf(
      "factor(%s, levels = %s%s)", plain_code(as.character(x)), plain_code(levels(x)),
      if (is.ordered(x)) ", ordered = TRUE" else ""
    )
  } else if (identical(class(x), "data.frame")) {
    columns <- gsub("\n", "\n  ", vapply(x, format_value, ""), fixed = TRUE)
    syntactic <- make.names(names(x)) == names(x)
    names <- ifelse(syntactic, names(x), paste0("`", names(x), "`"))
    lines <- c(paste(names, "=", columns), if (!all(syntactic)) "check.names = FALSE")
    paste0("data.frame(\n", paste0("  ", lines, collapse = ",\n"), "\n)")
  }
  if (is.null(code)) return(NULL)
  if (same_value(eval(parse(text = code, keep.source = FALSE), baseenv()), x)) code
}

# as.POSIXct() can differ in how it orders its attributes.
same_value <- function(x, y) {
  isTRUE(all.equal(x, y, tolerance = 0)) && identical(class(x), class(y))
}

iso_date <- function(lt) {
  out <- sprintf("%04d-%02d-%02d", as.integer(lt$year + 1900), as.integer(lt$mon + 1L), as.integer(lt$mday))
  out[is.na(lt)] <- NA
  out
}

# ---- Naming draws -----------------------------------------------------------

# Find `x <- tc$draw(...)` in the test's source. A draw that can run more than
# once, or whose variable is assigned by several draws, gets a numbered name.
find_draws <- function(test_fn) {
  found <- list()
  add <- function(name, call, repeatable, branch, srcref) {
    found[[length(found) + 1L]] <<- list(
      name = name, call = call, repeatable = repeatable, in_loop = repeatable, branch = branch,
      srcref = srcref
    )
  }
  is_draw <- function(e) {
    is.call(e) && is.call(e[[1L]]) && identical(e[[1L]][[1L]], quote(`$`)) &&
      identical(e[[1L]][[3L]], quote(draw))
  }
  walk <- function(e, repeatable, branch, srcref) {
    if (!is.call(e)) return()
    head <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (head %in% c("<-", "=") && length(e) == 3L && is_draw(e[[3L]])) {
      name <- if (is.name(e[[2L]])) as.character(e[[2L]])
      if (!is.null(name)) return(add(name, e[[3L]], repeatable, branch, srcref))
    }
    refs <- attr(e, "srcref")
    repeatable <- repeatable || head %in% c("for", "while", "repeat", "function", "lapply", "sapply",
                                            "vapply", "replicate", "Map")
    branch <- branch || head %in% c("if", "switch", "&&", "||")
    for (i in seq_along(e)) {
      # An empty argument, as in x[1, ], can't be passed on.
      if (!identical(e[[i]], quote(expr = ))) {
        walk(e[[i]], repeatable, branch, if (head == "{" && length(refs) >= i) refs[[i]] else srcref)
      }
    }
  }
  source <- attr(test_fn, "hegel_source")
  walk(body(if (is.null(source)) test_fn else source), FALSE, FALSE, NULL)
  names <- vapply(found, function(d) d$name, "")
  for (i in seq_along(found)) {
    if (sum(names == names[[i]]) > 1L) found[[i]]$repeatable <- TRUE
  }
  found
}

find_draw_name <- function(draws, state, call) {
  unnamed <- list(name = "draw", repeatable = TRUE)
  bare <- call
  attr(bare, "srcref") <- NULL
  hits <- which(vapply(draws, function(d) identical(d$call, bare, ignore.srcref = TRUE), NA))
  ref <- attr(call, "srcref")
  if (length(hits) > 1L && !is.null(ref)) {
    same <- vapply(hits, function(i) identical(as.integer(draws[[i]]$srcref), as.integer(ref)), NA)
    if (any(same)) hits <- hits[same]
  }
  if (length(hits) > 1L) {
    # The same call twice, and no source positions to tell them apart. They run
    # in order, unless one is in a loop or a branch.
    plain <- !any(vapply(draws[hits], function(d) d$branch || d$in_loop, NA))
    left <- hits[state$used[hits] == 0L]
    hits <- if (plain && length(left)) left[[1L]] else integer()
  }
  if (length(hits) != 1L) return(unnamed)
  state$used[[hits]] <- state$used[[hits]] + 1L
  draws[[hits]]
}

# `x` for a name used once, otherwise the next free one of `x_1`, `x_2`, ...
display_name <- function(state, draw) {
  name <- draw$name
  if (draw$repeatable || name %in% state$taken) {
    n <- if (is.na(state$counts[name])) 0L else state$counts[[name]]
    repeat {
      n <- n + 1L
      shown <- paste0(name, "_", n)
      if (!shown %in% state$taken) break
    }
    state$counts[[name]] <- n
    name <- shown
  }
  state$taken <- c(state$taken, name)
  if (make.names(name) == name) name else paste0("`", name, "`")
}

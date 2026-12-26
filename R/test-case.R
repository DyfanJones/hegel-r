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

draw_in_span <- function(tc, generator) {
  label <- labels[[generator$name]]
  if (is.null(label)) {
    label <- label_of(generator$name)
  }
  # For simple values, C does it all in one call.
  if (inherits(generator, "hegel_element")) {
    return(draw_elements(generator, tc, ONE, label))
  }
  or_stop(.Call(C_span_start, tc$handle, label))
  value <- do_draw(generator, tc)
  or_stop(.Call(C_span_stop, tc$handle, FALSE))
  value
}

# Write a value as R code, so that it can be pasted back into R.
format_value <- function(x) {
  # Our own version for types that deparse() writes as their internals, such as
  # structure(20454, class = "Date"). It is only used if it gives the same value.
  code <- tryCatch(readable_code(x), error = function(e) NULL)
  if (is.null(code)) plain_code(without_pointer(x)) else code
}

plain_code <- function(x) {
  control <- c(
    "keepNA",
    "keepInteger",
    "niceNames",
    "showAttributes",
    "digits17"
  )
  paste(deparse(x, control = control), collapse = "\n  ")
}

readable_code <- function(x) {
  code <- if (
    (is.character(x) || is.list(x)) &&
      !is.object(x) &&
      length(x) &&
      !is.null(names(x)) &&
      all(names(x) %in% "")
  ) {
    # c() and list() can't give names that are all empty.
    sprintf(
      "structure(%s, names = %s)",
      format_value(unname(x)),
      plain_code(names(x))
    )
  } else if (
    is.atomic(x) &&
      !is.object(x) &&
      identical(names(attributes(x)), "dim") &&
      length(dim(x)) == 2L
  ) {
    sprintf(
      "matrix(%s, nrow = %d, ncol = %d)",
      format_value(as.vector(x)),
      nrow(x),
      ncol(x)
    )
  } else if (
    is.character(x) && !is.object(x) && all(names(attributes(x)) %in% "names")
  ) {
    text_code(x)
  } else if (
    is.double(x) &&
      !is.object(x) &&
      all(names(attributes(x)) %in% "names") &&
      (.Machine$double.xmax %in%
        abs(x) ||
        !is_close(read_code(plain_code(x)), x))
  ) {
    number_code(x)
  } else if (
    is.list(x) &&
      !is.object(x) &&
      length(x) &&
      all(names(attributes(x)) %in% "names")
  ) {
    list_code(x)
  } else if (identical(class(x), "Date")) {
    sprintf("as.Date(%s)", plain_code(iso_date(as.POSIXlt(x))))
  } else if (
    identical(class(x), c("POSIXct", "POSIXt")) &&
      is.character(attr(x, "tzone"))
  ) {
    lt <- as.POSIXlt(x)
    time <- sprintf(
      "%s %02d:%02d:%02d",
      iso_date(lt),
      lt$hour,
      lt$min,
      as.integer(lt$sec)
    )
    time[is.na(x)] <- NA
    sprintf(
      "as.POSIXct(%s, tz = %s)",
      plain_code(time),
      plain_code(attr(x, "tzone"))
    )
  } else if (identical(class(x), c("hms", "difftime"))) {
    # Only used if hms is installed, as this code is run to check it.
    s <- as.double(x)
    if (all(is.na(s) | s == floor(s))) {
      time <- sprintf(
        "%02.0f:%02.0f:%02.0f",
        s %/% 3600,
        s %/% 60 %% 60,
        s %% 60
      )
      time[is.na(s)] <- NA
      sprintf("hms::as_hms(%s)", plain_code(time))
    } else {
      # as_hms() loses a little when it reads part of a second.
      sprintf("hms::hms(%s)", plain_code(s))
    }
  } else if (identical(class(x), "difftime")) {
    sprintf(
      "as.difftime(%s, units = %s)",
      plain_code(as.double(x)),
      plain_code(units(x))
    )
  } else if (is.factor(x)) {
    sprintf(
      "factor(%s, levels = %s%s)",
      plain_code(as.character(x)),
      plain_code(levels(x)),
      if (is.ordered(x)) ", ordered = TRUE" else ""
    )
  } else if (identical(class(x), "data.frame") && length(x) == 0L) {
    if (nrow(x) == 0L) {
      "data.frame()"
    } else {
      sprintf("data.frame(row.names = 1:%d)", nrow(x))
    }
  } else if (
    identical(class(x), "data.frame") &&
      any(vapply(x, function(v) is.list(v) || length(dim(v)) > 0L, NA))
  ) {
    # data.frame() would split up a column that is a list, a matrix or a data frame.
    sprintf(
      "structure(%s, class = \"data.frame\", row.names = %s)",
      list_code(as.list(x)),
      plain_code(attr(x, "row.names"))
    )
  } else if (identical(class(x), "data.frame")) {
    columns_code("data.frame", x, check_names = TRUE)
  } else if (identical(class(x), c("tbl_df", "tbl", "data.frame"))) {
    # Only used if the package is installed, as this code is run to check it.
    if (length(x)) {
      columns_code("tibble::tibble", x)
    } else {
      sprintf("tibble::tibble(.rows = %d)", nrow(x))
    }
  } else if (identical(class(x), c("data.table", "data.frame"))) {
    columns_code("data.table::data.table", x)
  }
  if (is.null(code)) {
    return(NULL)
  }
  if (same_value(without_pointer(read_code(code)), without_pointer(x))) {
    code
  }
}

# A call to `fn` with an argument for each column.
columns_code <- function(fn, x, check_names = FALSE) {
  columns <- gsub("\n", "\n  ", vapply(x, format_value, ""), fixed = TRUE)
  syntactic <- make.names(names(x)) == names(x)
  names <- ifelse(syntactic, names(x), paste0("`", names(x), "`"))
  lines <- c(
    paste(names, "=", columns),
    if (check_names && !all(syntactic)) "check.names = FALSE"
  )
  paste0(fn, "(\n", paste0("  ", lines, collapse = ",\n"), "\n)")
}

# A data.table has a pointer to itself, which can't be written as code. It works without.
without_pointer <- function(x) {
  if (inherits(x, "data.table")) {
    attr(x, ".internal.selfref") <- NULL
  }
  x
}

same_value <- function(x, y) {
  is_close(x, y) &&
    identical(class(x), class(y)) &&
    (!is.character(x) || identical(Encoding(x), Encoding(y)))
}

# On ARM, R can be out by a rounding error when it reads a number with 17 digits, so allow
# for that in each number. all.equal() looks at the average difference instead, which goes
# wrong when the numbers are so large that their sum is Inf.
is_close <- function(x, y) {
  if (!(is.double(x) && is.double(y)) && !(is.list(x) && is.list(y))) {
    return(isTRUE(all.equal(x, y, check.environment = FALSE)))
  }
  # as.POSIXct() can differ in how it orders its attributes.
  kept <- names(attributes(x))
  if (
    length(x) != length(y) ||
      !setequal(kept, names(attributes(y))) ||
      !all(vapply(kept, function(a) is_close(attr(x, a), attr(y, a)), NA))
  ) {
    return(FALSE)
  }
  # A time is written as text, so it has no rounding error.
  tolerance <- if (inherits(x, "POSIXct")) 0 else 1e-14
  x <- unclass(x)
  y <- unclass(y)
  if (is.list(x)) {
    return(all(as.logical(Map(is_close, x, y))))
  }
  missing <- is.na(x)
  identical(as.vector(missing), as.vector(is.na(y))) &&
    all((x == y | abs(x - y) <= tolerance * pmin(abs(x), abs(y)))[!missing])
}

read_code <- function(code) {
  eval(parse(text = code, keep.source = FALSE), baseenv())
}

# Numbers that R may not read back from their digits. On ARM, it reads the largest number
# as Inf, and on Windows it also writes the last digit wrong. Hegel often tries that one,
# so write its name. It can be wrong about very small numbers too. Those are written in
# hexadecimal, which is exact, but only if they need it. On Windows, R can't read the
# smallest of all that way, so they are multiples of the smallest there is.
number_code <- function(x) {
  codes <- vapply(
    unname(x),
    function(number) {
      code <- plain_code(number)
      if (number %in% .Machine$double.xmax) {
        ".Machine$double.xmax"
      } else if (number %in% -.Machine$double.xmax) {
        "-.Machine$double.xmax"
      } else if (is_close(read_code(code), number)) {
        code
      } else if (abs(number) < .Machine$double.xmin) {
        sprintf("%.0f * 2^-1074", number * 2^1000 * 2^74)
      } else {
        sprintf("%a", number)
      }
    },
    ""
  )
  if (length(codes) == 1L && is.null(names(x))) {
    return(codes)
  }
  sprintf("c(%s)", paste0(name_codes(x), codes, collapse = ", "))
}

# Text that deparse() doesn't write well: strings in Latin-1, which would paste back
# as UTF-8, characters that look like nothing or like a space, and anything beyond
# ASCII when R isn't running in UTF-8.
text_code <- function(x) {
  if (all(is.na(x) | !grepl("[^ -~]", enc2utf8(x), perl = TRUE))) {
    return(NULL)
  }
  codes <- vapply(enc2utf8(x), quote_text, "", USE.NAMES = FALSE)
  latin1 <- Encoding(x) == "latin1"
  codes[latin1] <- sprintf('iconv(%s, "UTF-8", "latin1")', codes[latin1])
  if (length(codes) == 1L && is.null(names(x))) {
    return(codes)
  }
  sprintf("c(%s)", paste0(name_codes(x), codes, collapse = ", "))
}

# Elements in the same way as other values. On one line if they fit.
list_code <- function(x) {
  codes <- paste0(name_codes(x), vapply(x, format_value, "", USE.NAMES = FALSE))
  one_line <- sprintf("list(%s)", paste(codes, collapse = ", "))
  if (nchar(one_line) <= 80L && !any(grepl("\n", codes, fixed = TRUE))) {
    return(one_line)
  }
  paste0(
    "list(\n",
    paste0("  ", gsub("\n", "\n  ", codes, fixed = TRUE), collapse = ",\n"),
    "\n)"
  )
}

# `name = ` for each element, or nothing for one without a name.
name_codes <- function(x) {
  nms <- names(x)
  if (is.null(nms)) {
    return(rep("", length(x)))
  }
  simple <- make.names(nms) == nms & !grepl("[^ -~]", nms, perl = TRUE)
  ifelse(
    nms == "",
    "",
    paste0(ifelse(simple, nms, vapply(nms, quote_text, "")), " = ")
  )
}

quote_text <- function(s) {
  if (is.na(s)) {
    return("NA")
  }
  code <- utf8ToInt(s)
  chars <- strsplit(s, "", fixed = TRUE)[[1L]]
  known <- c(
    "\\" = "\\\\",
    "\"" = "\\\"",
    "\n" = "\\n",
    "\t" = "\\t",
    "\r" = "\\r"
  )
  escape <- code < 32L |
    code == 127L |
    (code > 127L &
      (!l10n_info()[["UTF-8"]] | grepl("^[\\p{Z}\\p{C}]", chars, perl = TRUE)))
  # R on Windows can't read a string with both an escape and one of these as itself.
  if (any(escape & !chars %in% names(known))) {
    escape <- escape | code > 65535L
  }
  out <- ifelse(
    escape,
    sprintf(ifelse(code > 65535L, "\\U%08x", "\\u%04x"), code),
    chars
  )
  simple <- chars %in% names(known)
  out[simple] <- known[chars[simple]]
  paste0("\"", paste(out, collapse = ""), "\"")
}

iso_date <- function(lt) {
  out <- sprintf(
    "%04d-%02d-%02d",
    as.integer(lt$year + 1900),
    as.integer(lt$mon + 1L),
    as.integer(lt$mday)
  )
  out[is.na(lt)] <- NA
  out
}

# ---- Naming draws -----------------------------------------------------------

# Find `x <- tc$draw(...)` in the test's source. A draw that can run more than
# once, or whose variable is assigned by several draws, gets a numbered name.
find_draws <- function(test_fn) {
  found <- list()
  add <- function(name, call, repeatable, branch, srcref, used_for = NULL) {
    found[[length(found) + 1L]] <<- list(
      used_for = used_for,
      name = name,
      call = call,
      repeatable = repeatable,
      in_loop = repeatable,
      branch = branch,
      srcref = srcref
    )
  }
  is_draw <- function(e) {
    is.call(e) &&
      is.call(e[[1L]]) &&
      identical(e[[1L]][[1L]], quote(`$`)) &&
      identical(e[[1L]][[3L]], quote(draw))
  }
  # `target` is the variable that the expression around `e` is assigned to.
  walk <- function(e, repeatable, branch, srcref, target = NULL) {
    if (!is.call(e)) {
      return()
    }
    head <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (head %in% c("<-", "=") && length(e) == 3L && is_draw(e[[3L]])) {
      name <- if (is.name(e[[2L]])) as.character(e[[2L]])
      if (!is.null(name)) return(add(name, e[[3L]], repeatable, branch, srcref))
    }
    # In `x <- f(tc$draw(g))`, x isn't what was drawn, so it can't have that name.
    if (head %in% c("<-", "=") && length(e) == 3L && is.name(e[[2L]])) {
      return(walk(e[[3L]], repeatable, branch, srcref, as.character(e[[2L]])))
    }
    if (is_draw(e) && !is.null(target)) {
      add("draw", e, TRUE, branch, srcref, target)
    }
    if (head %in% c("{", "function")) {
      target <- NULL
    }
    refs <- attr(e, "srcref")
    repeatable <- repeatable ||
      head %in%
        c(
          "for",
          "while",
          "repeat",
          "function",
          "lapply",
          "sapply",
          "vapply",
          "replicate",
          "Map"
        )
    branch <- branch || head %in% c("if", "switch", "&&", "||")
    for (i in seq_along(e)) {
      # An empty argument, as in x[1, ], can't be passed on.
      if (!identical(e[[i]], quote(expr = ))) {
        ref <- if (head == "{" && length(refs) >= i) refs[[i]] else srcref
        walk(e[[i]], repeatable, branch, ref, target)
      }
    }
  }
  walk(body(test_fn), FALSE, FALSE, NULL)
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
  hits <- which(vapply(
    draws,
    function(d) identical(d$call, bare, ignore.srcref = TRUE),
    NA
  ))
  ref <- attr(call, "srcref")
  if (length(hits) > 1L && !is.null(ref)) {
    same <- vapply(
      hits,
      function(i) identical(as.integer(draws[[i]]$srcref), as.integer(ref)),
      NA
    )
    if (any(same)) hits <- hits[same]
  }
  if (length(hits) > 1L) {
    # The same call twice, and no source positions to tell them apart. They run
    # in order, unless one is in a loop or a branch.
    plain <- !any(vapply(draws[hits], function(d) d$branch || d$in_loop, NA))
    left <- hits[state$used[hits] == 0L]
    hits <- if (plain && length(left)) left[[1L]] else integer()
  }
  if (length(hits) != 1L) {
    return(unnamed)
  }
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

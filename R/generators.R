new_generator <- function(draw, label) {
  structure(list(draw = draw, label = label), class = "hegel_generator")
}

is_generator <- function(x) inherits(x, "hegel_generator")

check_generator <- function(x, arg) {
  if (!is_generator(x)) {
    stop(sprintf("`%s` must be a generator, such as `gen_integer()`.", arg), call. = FALSE)
  }
  x
}

#' @export
print.hegel_generator <- function(x, ...) {
  cat("<hegel_generator> ", x$label, "\n", sep = "")
  invisible(x)
}

check_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    stop(sprintf("`%s` must be TRUE or FALSE.", arg), call. = FALSE)
  }
  x
}

check_number <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x)) {
    stop(sprintf("`%s` must be a single number.", arg), call. = FALSE)
  }
  as.double(x)
}

# A size is one number (exact) or c(min, max).
check_size <- function(x, arg) {
  ok <- is.numeric(x) && length(x) %in% 1:2 && !anyNA(x) && all(is.finite(x)) &&
    all(x >= 0) && all(x == trunc(x)) && x[[1L]] <= x[[length(x)]]
  if (!ok) {
    stop(
      sprintf("`%s` must be one whole number, or `c(min, max)`, and not negative.", arg),
      call. = FALSE
    )
  }
  as.double(rep_len(x, 2L))
}

vector_generator <- function(kind, min = 0, max = 0, len, na, nan = FALSE, inf = FALSE,
                             strings = function() NULL, label) {
  len <- check_size(len, "len")
  flags <- c(check_flag(na, "na"), check_flag(nan, "nan"), check_flag(inf, "inf"))
  new_generator(
    function(tc) or_stop(.Call(C_draw_vector, tc, kind, min, max, len, flags, strings())),
    sprintf("%s[%s]%s", label, paste(unique(len), collapse = ".."), if (na) " with NA" else "")
  )
}

#' Generate atomic vectors
#'
#' Each generator makes a vector. By default it has length one; use `len` for
#' other lengths, including ranges that start at zero.
#'
#' Missing values are off by default. Turn them on with `na = TRUE` to test
#' code that should cope with them.
#'
#' @param min,max Smallest and largest value to generate.
#' @param len Length of the vector: one number for an exact length, or
#'   `c(min, max)` for a range.
#' @param na If `TRUE`, some elements are `NA`.
#' @param nan,inf If `TRUE`, `NaN` or infinite values can be generated.
#'   Infinite values also need the matching bound to be infinite.
#' @param chars Number of characters in each string, as for `len`.
#' @param alphabet Which characters to use. `"unicode"` covers emoji, combining
#'   marks and control characters, but never the NUL character, which R strings
#'   can't hold. Strings are marked as UTF-8.
#' @return A generator, for use with [check_property()] or [gen_sample()].
#' @name gen_vectors
#' @examples
#' gen_sample(gen_integer(1, 6), 3)
#' gen_sample(gen_double(0, 1, len = c(0, 5), na = TRUE), 3)
#' gen_sample(gen_character(chars = c(0, 8), alphabet = "ascii"), 3)
NULL

#' @rdname gen_vectors
#' @export
gen_integer <- function(min = -.Machine$integer.max, max = .Machine$integer.max,
                        len = 1, na = FALSE) {
  min <- check_number(min, "min")
  max <- check_number(max, "max")
  # -.Machine$integer.max - 1 is how R stores NA, so it isn't a valid integer.
  limit <- .Machine$integer.max
  if (min > max || min < -limit || max > limit || min != trunc(min) || max != trunc(max)) {
    stop("`min` and `max` must be whole numbers in integer range, with `min <= max`.", call. = FALSE)
  }
  vector_generator(0L, min, max, len = len, na = na, label = "integer")
}

#' @rdname gen_vectors
#' @export
gen_double <- function(min = -Inf, max = Inf, len = 1, na = FALSE, nan = FALSE, inf = FALSE) {
  min <- check_number(min, "min")
  max <- check_number(max, "max")
  if (min > max) stop("`min` must not be greater than `max`.", call. = FALSE)
  vector_generator(1L, min, max, len = len, na = na, nan = nan, inf = inf, label = "double")
}

#' @rdname gen_vectors
#' @export
gen_logical <- function(len = 1, na = FALSE) {
  vector_generator(2L, len = len, na = na, label = "logical")
}

#' @rdname gen_vectors
#' @export
gen_character <- function(len = 1, chars = c(0, 20), alphabet = c("unicode", "ascii", "latin1"),
                          na = FALSE) {
  chars <- check_size(chars, "chars")
  alphabet <- match.arg(alphabet)
  codec <- c(unicode = "utf-8", ascii = "ascii", latin1 = "latin-1")[[alphabet]]
  # Built on first use and rebuilt if needed: pointers don't survive saving a
  # generator, or storing one in a package.
  handle <- NULL
  strings <- function() {
    if (!.Call(C_is_live, handle)) handle <<- .Call(C_string_generator, chars, codec)
    handle
  }
  vector_generator(3L, len = len, na = na, strings = strings, label = "character")
}

#' Combine generators
#'
#' * `gen_constant()` always gives the same value.
#' * `gen_element()` picks one element of a vector or list. Failures shrink
#'   towards the first.
#' * `gen_one_of()` picks one of several generators. Failures shrink towards the
#'   first.
#' * `gen_list()` makes a list. Give one generator and a `len` for a list of
#'   varying length, or several named generators for a record.
#' * `gen_map()` transforms what a generator makes.
#' * `gen_compose()` builds a value step by step, where later draws can depend
#'   on earlier ones.
#'
#' @param value Any R object.
#' @param x A non-empty vector or list.
#' @param ... Generators.
#' @param len Length of the list: a number or `c(min, max)`. Only used with a
#'   single, unnamed generator.
#' @param gen A generator.
#' @param f For `gen_map()`, a function of the generated value. For
#'   `gen_compose()`, a function of `draw`; call `draw(gen)` to get a value.
#' @return A generator.
#' @name gen_combine
#' @examples
#' gen_sample(gen_element(c("a", "b", "c")), 3)
#' gen_sample(gen_map(gen_integer(1, 9), function(x) x * 10L), 3)
#'
#' # A data frame whose columns have the same length
#' gen_df <- gen_compose(function(draw) {
#'   n <- draw(gen_integer(0, 5))
#'   data.frame(id = seq_len(n), value = draw(gen_double(0, 1, len = n)))
#' })
#' gen_sample(gen_df, 2)
NULL

#' @rdname gen_combine
#' @export
gen_constant <- function(value) {
  force(value)
  new_generator(function(tc) value, "constant")
}

#' @rdname gen_combine
#' @export
gen_element <- function(x) {
  if (length(x) == 0L) stop("`x` must not be empty.", call. = FALSE)
  index <- gen_integer(1L, length(x))
  new_generator(function(tc) x[[index$draw(tc)]], sprintf("one of %d elements", length(x)))
}

#' @rdname gen_combine
#' @export
gen_one_of <- function(...) {
  gens <- list(...)
  if (length(gens) == 0L) stop("Give at least one generator.", call. = FALSE)
  for (g in gens) check_generator(g, "...")
  index <- gen_integer(1L, length(gens))
  labels <- vapply(gens, function(g) g$label, "")
  new_generator(
    function(tc) gens[[index$draw(tc)]]$draw(tc),
    paste(labels, collapse = " or ")
  )
}

#' @rdname gen_combine
#' @export
gen_list <- function(..., len = c(0, 10)) {
  gens <- list(...)
  if (length(gens) == 0L) stop("Give at least one generator.", call. = FALSE)
  for (g in gens) check_generator(g, "...")
  if (length(gens) > 1L || !is.null(names(gens))) {
    if (!missing(len)) {
      stop("`len` can only be used with a single, unnamed generator.", call. = FALSE)
    }
    return(new_generator(function(tc) lapply(gens, function(g) g$draw(tc)), "record"))
  }
  len <- check_size(len, "len")
  gen <- gens[[1L]]
  new_generator(
    function(tc) {
      coll <- or_stop(.Call(C_collection_new, tc, len))
      on.exit(.Call(C_collection_free, coll))
      out <- list()
      while (or_stop(.Call(C_collection_more, tc, coll))) {
        or_stop(.Call(C_span_start, tc))
        # list() keeps the slot when the element is NULL.
        out[length(out) + 1L] <- list(gen$draw(tc))
        or_stop(.Call(C_span_stop, tc))
      }
      out
    },
    sprintf("list of %s", gen$label)
  )
}

#' @rdname gen_combine
#' @export
gen_map <- function(gen, f) {
  check_generator(gen, "gen")
  f <- match.fun(f)
  new_generator(function(tc) f(gen$draw(tc)), sprintf("mapped %s", gen$label))
}

#' @rdname gen_combine
#' @export
gen_compose <- function(f) {
  f <- match.fun(f)
  new_generator(
    function(tc) f(function(gen) check_generator(gen, "gen")$draw(tc)),
    "composed"
  )
}

#' See what a generator makes
#'
#' @param gen A generator.
#' @param n Number of values.
#' @param seed Seed, or `NULL` for different values each time.
#' @return A list of up to `n` values. There can be fewer when the generator has
#'   few possible values.
#' @export
#' @examples
#' gen_sample(gen_integer(1, 100), 5)
gen_sample <- function(gen, n = 10, seed = NULL) {
  check_generator(gen, "gen")
  n <- check_count(n, "n")
  run <- .Call(C_run_start, n, check_seed(seed), NULL, FALSE)
  on.exit(.Call(C_run_free, run))
  out <- list()
  while (!is.null(tc <- .Call(C_next_case, run))) {
    status <- tryCatch(
      {
        out[length(out) + 1L] <- list(gen$draw(tc))
        STATUS_VALID
      },
      hegel_stop_case = function(e) STATUS_OVERRUN,
      hegel_discard_case = function(e) STATUS_INVALID
    )
    .Call(C_case_done, tc, status, NULL)
  }
  out
}

#' Numbers and logical values
#'
#' Each generator makes a single value. Use [gs_vectors()] for longer vectors.
#'
#' `allow_na` is specific to R. When it is `TRUE`, some values are `NA`. Failures
#' only shrink to `NA` when an ordinary value wouldn't fail.
#'
#' @param min_value,max_value Smallest and largest value. `NULL` means no limit,
#'   apart from the range of the type.
#' @param allow_na If `TRUE`, `NA` can be generated.
#' @param allow_nan,allow_infinity Whether to generate `NaN` and infinite values.
#'   By default, `NaN` is allowed when there are no limits, and each infinity when
#'   there is no limit in its direction.
#' @param allow_subnormal Whether to generate numbers so close to zero that they
#'   lose precision.
#' @param min_value_exclusive,max_value_exclusive Limits that can't themselves be
#'   generated. Use these instead of `min_value` and `max_value`.
#' @param p Probability of `TRUE`.
#' @return A generator.
#' @name gs_numbers
#' @examples
#' hegel_examples(gs_integers(1, 6), 3)
#' hegel_examples(gs_doubles(0, 1), 3)
#' hegel_examples(gs_booleans(allow_na = TRUE), 3)
NULL

#' @rdname gs_numbers
#' @export
gs_integers <- function(min_value = NULL, max_value = NULL, allow_na = FALSE) {
  # -.Machine$integer.max - 1 is how R stores NA, so it isn't a valid integer.
  limit <- .Machine$integer.max
  min <- number_or(min_value, "min_value", -limit)
  max <- number_or(max_value, "max_value", limit)
  if (!is_whole(min) || !is_whole(max) || min < -limit || max > limit) {
    invalid_argument(
      "`min_value` and `max_value` must be whole numbers that fit in an R integer."
    )
  }
  check_order(min, max)
  element_generator(
    "integers",
    "integer",
    integer(),
    min,
    max,
    allow_na = allow_na
  )
}

#' @rdname gs_numbers
#' @export
gs_doubles <- function(
  min_value = NULL,
  max_value = NULL,
  allow_nan = NULL,
  allow_infinity = NULL,
  allow_subnormal = TRUE,
  min_value_exclusive = NULL,
  max_value_exclusive = NULL,
  allow_na = FALSE
) {
  bound <- function(value, exclusive, arg, default) {
    if (!is.null(value) && !is.null(exclusive)) {
      invalid_argument("Give `", arg, "` or `", arg, "_exclusive`, not both.")
    }
    if (!is.null(exclusive)) {
      return(check_number(exclusive, paste0(arg, "_exclusive")))
    }
    number_or(value, arg, default)
  }
  min <- bound(min_value, min_value_exclusive, "min_value", -Inf)
  max <- bound(max_value, max_value_exclusive, "max_value", Inf)
  check_order(min, max)
  if (is.null(allow_nan)) {
    allow_nan <- min == -Inf && max == Inf
  }
  if (is.null(allow_infinity)) {
    allow_infinity <- min == -Inf || max == Inf
  }
  check_flag(allow_nan, "allow_nan")
  check_flag(allow_infinity, "allow_infinity")
  if (allow_nan && (min > -Inf || max < Inf)) {
    invalid_argument("`allow_nan` can't be combined with a limit.")
  }
  if (allow_infinity && min > -Inf && max < Inf) {
    invalid_argument("`allow_infinity` can't be combined with both limits.")
  }
  element_generator(
    "doubles",
    "double",
    double(),
    min,
    max,
    allow_na = allow_na,
    nan = allow_nan,
    inf = allow_infinity,
    exclude_min = !is.null(min_value_exclusive),
    exclude_max = !is.null(max_value_exclusive),
    subnormal = check_flag(allow_subnormal, "allow_subnormal")
  )
}

#' @rdname gs_numbers
#' @export
gs_booleans <- function(allow_na = FALSE) {
  element_generator("booleans", "logical", logical(), allow_na = allow_na)
}

#' @rdname gs_numbers
#' @export
gs_weighted_booleans <- function(p, allow_na = FALSE) {
  p <- check_number(p, "p")
  if (p < 0 || p > 1) {
    invalid_argument("`p` must be between 0 and 1.")
  }
  element_generator(
    "weighted_booleans",
    "logical",
    logical(),
    allow_na = allow_na,
    p = p
  )
}

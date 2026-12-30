check_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    invalid_argument("`", arg, "` must be TRUE or FALSE.")
  }
  x
}

check_number <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x)) {
    invalid_argument("`", arg, "` must be a single number.")
  }
  as.double(x)
}

number_or <- function(x, arg, default) {
  if (is.null(x)) default else check_number(x, arg)
}

check_string <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    invalid_argument("`", arg, "` must be a single string.")
  }
  x
}

is_whole <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x == trunc(x)
}

check_whole <- function(x, arg, min) {
  if (!is_whole(x) || x < min) {
    limit <- if (min == 0) "isn't negative" else paste("is at least", min)
    invalid_argument("`", arg, "` must be a whole number that ", limit, ".")
  }
  x
}

check_order <- function(min, max, than = "greater") {
  if (min > max) {
    invalid_argument("`min_value` must not be ", than, " than `max_value`.")
  }
}

# c(min, max), with Inf for no upper limit.
check_sizes <- function(min_size, max_size) {
  check_whole(min_size, "min_size", 0)
  if (is.null(max_size)) {
    max_size <- Inf
  }
  if (
    !identical(max_size, Inf) && !(is_whole(max_size) && max_size >= min_size)
  ) {
    invalid_argument(
      "`max_size` must be NULL, or a whole number that isn't below `min_size`."
    )
  }
  as.double(c(min_size, max_size))
}

# One or more strings, with none missing.
is_text <- function(x) is.character(x) && length(x) > 0L && !anyNA(x)

has_unique_names <- function(x) {
  nms <- names(x)
  !is.null(nms) && all(nzchar(nms)) && !anyDuplicated(nms)
}

check_generator <- function(x, arg) {
  if (!inherits(x, "hegel_generator")) {
    hint <- if (is.function(x)) " Did you forget to call it?" else ""
    invalid_argument(
      "`",
      arg,
      "` must be a generator, such as `gs_integers()`.",
      hint
    )
  }
  x
}

check_generators <- function(gens) {
  for (g in gens) {
    check_generator(g, "...")
  }
  gens
}

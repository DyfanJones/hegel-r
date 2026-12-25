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

check_string <- function(x, arg) {
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    invalid_argument("`", arg, "` must be a single string.")
  }
  x
}

is_whole <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x == trunc(x)
}

# c(min, max), with Inf for no upper limit.
check_sizes <- function(min_size, max_size) {
  if (!is_whole(min_size) || min_size < 0) {
    invalid_argument("`min_size` must be a whole number that isn't negative.")
  }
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

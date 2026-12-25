#' Any R data
#'
#' `gs_anything()` is for checking that a function copes with whatever it is given.
#' Use it when the rule is that bad input gives a clear error, or `FALSE`, instead of
#' a confusing error or a wrong answer.
#'
#' `gs_any_vector()`, `gs_any_list()` and `gs_any_data_frame()` are for a function that
#' takes one of those, but doesn't mind what is in it.
#'
#' `gs_anything()` makes `NULL`, vectors of every type, matrices, factors, dates, date-times, durations,
#' lists, data frames and functions. They include the values that most often cause
#' trouble: empty vectors, `NA`, `NaN`, infinity, names that are missing or repeated,
#' text that isn't UTF-8, and data frames that have no rows or columns, or that have a
#' matrix or another data frame as a column. Failures shrink towards `NULL`, then
#' towards short vectors.
#'
#' If your function only takes numbers, say, `gs_vectors(gs_doubles(allow_na = TRUE))`
#' will test it more thoroughly.
#'
#' @param min_size,max_size,min_rows,max_rows Shortest and longest length, or fewest
#'   and most rows.
#' @param allow_na If `TRUE`, values can be `NA`.
#' @param nested If `TRUE`, a column can be a matrix or another data frame, as in what
#'   `jsonlite::fromJSON()` returns.
#' @return A generator.
#' @export
#' @examples
#' str(hegel_examples(gs_anything(), 5))
#' str(hegel_examples(gs_any_vector(), 3))
#'
#' # A bug: this gives an error for an empty vector, and for NA
#' is_blank <- function(x) if (is.null(x) || x == "") TRUE else FALSE
#' try(hegel_test(function(tc) {
#'   x <- tc$draw(gs_anything())
#'   stopifnot(is_blank(x) %in% c(TRUE, FALSE))
#' }))
gs_anything <- function() {
  # It takes no options, so one will do.
  if (is.null(anything$generator)) {
    anything$generator <- make_anything()
  }
  anything$generator
}

anything <- new.env(parent = emptyenv())

# Generators for the elements of any vector. gs_binary() makes whole vectors, so it isn't
# here. The first four can go in a matrix.
any_values <- function(allow_na = TRUE) {
  list(
    gs_booleans(allow_na = allow_na),
    gs_integers(allow_na = allow_na),
    gs_doubles(allow_na = allow_na),
    gs_text(
      max_size = 10,
      allow_na = allow_na,
      encodings = c("UTF-8", "latin1")
    ),
    gs_factors(c("a", "b", "c"), allow_na = allow_na),
    gs_dates(allow_na = allow_na),
    # Unlimited ones are slow, as the engine searches for clock changes.
    gs_datetimes("1970-01-01", "2050-01-01", allow_na = allow_na),
    gs_durations(allow_na = allow_na)
  )
}

any_simple_vector <- function(values, min_size = 0, max_size = 10) {
  do.call(
    gs_one_of,
    c(
      lapply(values, gs_vectors, min_size, max_size),
      list(gs_binary(min_size, max_size))
    )
  )
}

# One value that isn't a list.
any_simple <- function(values) {
  matrices <- gs_composite(function(tc) {
    rows <- tc$draw(gs_integers(0, 3))
    columns <- tc$draw(gs_integers(0, 3))
    size <- rows * columns
    x <- tc$draw(gs_vectors(tc$draw(gs_sampled_from(values[1:4])), size, size))
    matrix(x, rows, columns)
  })
  list(
    vectors = maybe_named(any_simple_vector(values)),
    matrices = matrices,
    data_frames = gs_integers(0, 5) |>
      gs_flat_map(function(rows) any_data_frame(values, rows)),
    functions = gs_sampled_from(list(identity, sum, function(...) NULL))
  )
}

any_list <- function(simple, min_size = 0, max_size = 4) {
  simple <- do.call(gs_one_of, c(list(gs_none()), unname(simple)))
  shallow <- maybe_named(gs_lists(simple, max_size = 4))
  maybe_named(gs_lists(gs_one_of(simple, shallow), min_size, max_size))
}

make_anything <- function() {
  simple <- any_simple(any_values())
  gs_one_of(
    gs_none(),
    simple$vectors,
    simple$matrices,
    any_list(simple),
    simple$data_frames,
    simple$functions
  )
}

#' @rdname gs_anything
#' @export
gs_any_vector <- function(min_size = 0, max_size = 10, allow_na = TRUE) {
  maybe_named(any_simple_vector(any_values(allow_na), min_size, max_size))
}

#' @rdname gs_anything
#' @export
gs_any_list <- function(min_size = 0, max_size = 4, allow_na = TRUE) {
  any_list(any_simple(any_values(allow_na)), min_size, max_size)
}

#' @rdname gs_anything
#' @export
gs_any_data_frame <- function(
  min_rows = 0,
  max_rows = 5,
  allow_na = TRUE,
  nested = FALSE
) {
  if (is.null(max_rows)) {
    invalid_argument("`max_rows` must be a whole number.")
  }
  check_sizes(min_rows, max_rows)
  rows <- gs_integers(min_rows, max_rows)
  check_flag(nested, "nested")
  values <- any_values(allow_na)
  gs_flat_map(rows, function(n) any_data_frame(values, n, nested))
}

# A column is usually a vector, but can be a matrix or another data frame, as in what
# jsonlite::fromJSON() returns.
any_data_frame <- function(values, rows, nested = TRUE) {
  gs_composite(function(tc) {
    columns <- list()
    for (i in seq_len(tc$draw(gs_integers(0, 4)))) {
      kind <- if (nested) {
        tc$draw(gs_sampled_from(c(
          "vector",
          "vector",
          "vector",
          "data frame",
          "matrix"
        )))
      }
      columns[[i]] <- if (identical(kind, "data frame")) {
        tc$draw(any_data_frame(values, rows, nested = FALSE))
      } else if (identical(kind, "matrix")) {
        width <- tc$draw(gs_integers(0, 3))
        x <- tc$draw(gs_vectors(
          tc$draw(gs_sampled_from(values[1:4])),
          rows * width,
          rows * width
        ))
        matrix(x, rows, width)
      } else {
        tc$draw(gs_vectors(tc$draw(gs_sampled_from(values)), rows, rows))
      }
    }
    names(columns) <- letters[seq_along(columns)]
    structure(columns, class = "data.frame", row.names = seq_len(rows))
  })
}

# Names can be missing or repeated, as they can in R.
maybe_named <- function(generator) {
  force(generator)
  gs_composite(function(tc) {
    x <- tc$draw(generator)
    if (length(x) && !is.raw(x) && tc$draw(gs_weighted_booleans(0.25))) {
      names(x) <- tc$draw(gs_vectors(
        gs_text("abc", max_size = 2),
        length(x),
        length(x)
      ))
    }
    x
  })
}

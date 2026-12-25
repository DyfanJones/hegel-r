#' Any R data
#'
#' For checking that a function copes with whatever it is given. Use it when the
#' rule is that bad input gives a clear error, or `FALSE`, instead of a confusing
#' error or a wrong answer.
#'
#' It makes `NULL`, vectors of every type, matrices, factors, dates, date-times,
#' lists, data frames and functions. They include the values that most often cause
#' trouble: empty vectors, `NA`, `NaN`, infinity, names that are missing or repeated,
#' text that isn't UTF-8, and data frames that have no rows or columns, or that have a
#' matrix or another data frame as a column. Failures shrink towards `NULL`, then
#' towards short vectors.
#'
#' If your function only takes numbers, say, `gs_vectors(gs_doubles(allow_na = TRUE))`
#' will test it more thoroughly.
#'
#' @return A generator.
#' @export
#' @examples
#' str(hegel_examples(gs_anything(), 5))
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

make_anything <- function() {
  # An unlimited gs_datetimes() is slow, as the engine searches for clock changes.
  times <- gs_datetimes("1970-01-01", "2050-01-01", allow_na = TRUE)
  values <- list(
    gs_booleans(allow_na = TRUE),
    gs_integers(allow_na = TRUE),
    gs_doubles(allow_na = TRUE),
    gs_text(max_size = 10, allow_na = TRUE, encodings = c("UTF-8", "latin1")),
    gs_factors(c("a", "b", "c"), allow_na = TRUE),
    gs_dates(allow_na = TRUE),
    times
  )
  vectors <- do.call(
    gs_one_of,
    c(lapply(values, gs_vectors, max_size = 10), list(gs_binary(max_size = 10)))
  )
  matrices <- gs_composite(function(tc) {
    rows <- tc$draw(gs_integers(0, 3))
    columns <- tc$draw(gs_integers(0, 3))
    size <- rows * columns
    x <- tc$draw(gs_vectors(tc$draw(gs_sampled_from(values[1:4])), size, size))
    matrix(x, rows, columns)
  })
  data_frames <- gs_integers(0, 5) |>
    gs_flat_map(function(rows) any_data_frame(values, rows))
  functions <- gs_sampled_from(list(identity, sum, function(...) NULL))
  simple <- gs_one_of(
    gs_none(),
    maybe_named(vectors),
    matrices,
    data_frames,
    functions
  )
  shallow <- maybe_named(gs_lists(simple, max_size = 4))
  deep <- maybe_named(gs_lists(gs_one_of(simple, shallow), max_size = 4))
  gs_one_of(
    gs_none(),
    maybe_named(vectors),
    matrices,
    deep,
    data_frames,
    functions
  )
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

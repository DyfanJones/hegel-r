#' Data frames
#'
#' Give a generator for each column. Rows are generated one at a time, so failures
#' shrink to the few rows that matter. Unless you set `min_rows`, some data frames
#' have no rows, as these often cause bugs.
#'
#' @param ... Named generators, one for each column. Each makes one value, for one
#'   row. For a column without repeats, such as an ID, use
#'   `gs_vectors(..., unique = TRUE)`, or `unique_by`, and leave its size to the data
#'   frame. For a list column, use `gs_lists()` in the same way. It takes a generator
#'   for what goes in each row.
#' @param min_rows,max_rows Fewest and most rows. `NULL` leaves the maximum to the
#'   engine.
#' @return A generator of base data frames. For a tibble or data.table, convert it
#'   with [gs_map()].
#' @export
#' @examples
#' orders <- gs_data_frames(
#'   id = gs_vectors(gs_integers(1, 1000), unique = TRUE),
#'   group = gs_factors(c("a", "b")),
#'   date = gs_dates("2026-01-01", "2026-12-31"),
#'   value = gs_doubles(0, 100, allow_na = TRUE),
#'   max_rows = 5
#' )
#' hegel_examples(orders, 2)
#'
#' # Each row of `tags` has a character vector
#' tags <- gs_lists(gs_vectors(gs_sampled_from(c("new", "sale")), max_size = 2))
#' posts <- gs_data_frames(id = gs_integers(1, 9), tags = tags, max_rows = 3)
#' str(hegel_examples(posts, 2))
#'
#' # A bug: the total is NA if any value is missing
#' try(hegel_test(function(tc) {
#'   df <- tc$draw(orders)
#'   stopifnot(!is.na(sum(df$value)))
#' }))
gs_data_frames <- function(..., min_rows = 0, max_rows = NULL) {
  columns <- list(...)
  nms <- names(columns)
  if (
    length(columns) == 0L ||
      is.null(nms) ||
      !all(nzchar(nms)) ||
      anyDuplicated(nms)
  ) {
    invalid_argument(
      "Give each column a different name, as in `gs_data_frames(x = gs_integers())`."
    )
  }
  size <- check_sizes(min_rows, max_rows)
  # For each column that can't have repeats, a function that gives what to compare.
  unique_by <- vector("list", length(columns))
  ptypes <- columns
  is_list <- vapply(columns, inherits, NA, "hegel_lists")
  for (i in seq_along(columns)) {
    column <- check_generator(columns[[i]], nms[[i]])
    if (is_list[[i]]) {
      column$ptype <- list()
    }
    if (is.null(column$ptype) && size[[1L]] == 0) {
      invalid_argument(
        "Can't tell what an empty `",
        nms[[i]],
        "` column looks like. Use ",
        "`gs_vectors(..., ptype = )` for it, `gs_lists()` for a list column, or set ",
        "`min_rows` to 1 or more."
      )
    }
    ptypes[i] <- list(column$ptype)
    # A whole vector or list says what the column's values are like. Its length is ours.
    if (is_list[[i]] || inherits(column, "hegel_vectors")) {
      if (!identical(column$size, c(0, Inf))) {
        invalid_argument(
          "Leave out the size of the `",
          nms[[i]],
          "` column. It has one value for each row."
        )
      }
      unique_by[i] <- list(if (column$unique) identity else column$unique_by)
      columns[[i]] <- column$elements
    }
  }
  new_generator(
    "hegel_data_frames",
    columns = columns,
    ptypes = ptypes,
    size = size,
    unique = which(!vapply(unique_by, is.null, NA)),
    unique_by = unique_by,
    is_list = is_list,
    # C can compare whole values, but not call a function or make a list.
    fast = all_elements(columns) &&
      !any(is_list) &&
      all(vapply(
        unique_by,
        function(f) is.null(f) || identical(f, identity),
        NA
      )),
    specs = fixed_specs(columns),
    name = "data_frames"
  )
}

#' @export
do_draw.hegel_data_frames <- function(generator, tc) {
  columns <- generator$columns
  out <- if (generator$fast) {
    draw_rows(columns, tc, generator$size, generator$unique, generator$specs)
  } else {
    draw_mixed_rows(generator, tc)
  }
  n <- length(out[[1L]])
  names(out) <- names(columns)
  attr(out, "row.names") <- .set_row_names(n)
  class(out) <- "data.frame"
  out
}

# The same as draw_rows(), for when some columns can only be drawn from R.
draw_mixed_rows <- function(generator, tc) {
  columns <- generator$columns
  coll <- or_stop(.Call(C_collection_new, tc$handle, generator$size))
  on.exit(.Call(C_collection_free, coll))
  rows <- keys <- list()
  label <- label_of("data_frame_row")
  while (or_stop(.Call(C_collection_more, tc$handle, coll))) {
    or_stop(.Call(C_span_start, tc$handle, label))
    row <- lapply(columns, function(g) draw_in_span(tc, g))
    or_stop(.Call(C_span_stop, tc$handle, FALSE))
    wrong <- lengths(row) != 1L & !generator$is_list
    if (any(wrong)) {
      invalid_argument(
        "The `",
        names(columns)[wrong][[1L]],
        "` column must make one value for each row. For a list column, put its ",
        "generator in `gs_lists()`."
      )
    }
    key <- lapply(generator$unique, function(i) {
      generator$unique_by[[i]](row[[i]])
    })
    repeated <- any(vapply(
      keys,
      function(k) any(as.logical(Map(identical, k, key))),
      NA
    ))
    if (repeated) {
      or_stop(.Call(C_collection_reject, tc$handle, coll))
    } else {
      rows[[length(rows) + 1L]] <- row
      keys[[length(keys) + 1L]] <- key
    }
  }
  if (length(rows) == 0L) {
    return(generator$ptypes)
  }
  lapply(seq_along(columns), function(i) {
    values <- lapply(rows, .subset2, i)
    if (generator$is_list[[i]]) values else do.call(c, values)
  })
}

#' Vectors, lists and samples
#'
#' * `gs_vectors()` makes an atomic vector, by joining single values.
#' * `gs_lists()` makes a list, whose elements can be anything.
#' * `gs_tuples()` makes a list with one element from each generator. Name the
#'   generators to get a named list.
#' * `gs_permutations()` puts `elements` in a random order.
#' * `gs_subsequences()` picks some of `elements` and keeps them in order.
#' * `gs_samples()` picks from `elements` in any order.
#'
#' @param elements For `gs_vectors()` and `gs_lists()`, a generator for the
#'   elements. For the others, a vector or list to pick from.
#' @param min_size,max_size Shortest and longest length. `NULL` leaves the maximum
#'   to the engine.
#' @param unique If `TRUE`, all elements are different.
#' @param unique_by A function that gives the part of an element that must be
#'   different, such as `function(x) x$id`.
#' @param ptype An empty vector of the right type, such as `character()`. Only
#'   needed when `gs_vectors()` can't tell what an empty vector should be.
#' @param ... Generators.
#' @param replacement If `TRUE`, an element can be picked more than once.
#' @return A generator.
#' @name gs_collections
#' @examples
#' hegel_examples(gs_vectors(gs_integers(0, 9), max_size = 5), 3)
#' hegel_examples(gs_tuples(id = gs_integers(1, 9), ok = gs_booleans()), 2)
#' hegel_examples(gs_permutations(1:5), 2)
#'
#' # Users can share a name, but not an ID
#' user <- gs_tuples(id = gs_integers(1, 9), name = gs_sampled_from(c("a", "b")))
#' users <- gs_lists(user, max_size = 3, unique_by = \(x) x$id)
#' str(hegel_examples(users, 2))
NULL

#' @rdname gs_collections
#' @export
gs_vectors <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  ptype = NULL,
  unique_by = NULL
) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_unique(unique, unique_by)
  if (is.null(ptype)) {
    ptype <- elements$ptype
  }
  if (is.null(ptype) && min_size == 0) {
    invalid_argument(
      "Can't tell what an empty vector of these elements looks like. ",
      "Give `ptype`, such as `ptype = character()`, or set `min_size` to 1 or more."
    )
  }
  new_generator(
    "hegel_vectors",
    elements = elements,
    size = size,
    unique = unique,
    unique_by = unique_by,
    name = paste0("vectors(", elements$name, ")"),
    ptype = ptype
  )
}

#' @export
do_draw.hegel_vectors <- function(generator, tc) {
  if (is_simple(generator)) {
    return(draw_simple(generator, tc))
  }
  values <- draw_values(generator, tc)
  if (length(values) == 0L) {
    return(generator$ptype)
  }
  if (!all(lengths(values) == 1L)) {
    invalid_argument(
      "`gs_vectors()` needs elements of length one. Use `gs_lists()` for others."
    )
  }
  do.call(c, values)
}

#' @rdname gs_collections
#' @export
gs_lists <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  unique_by = NULL
) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_unique(unique, unique_by)
  new_generator(
    "hegel_lists",
    elements = elements,
    size = size,
    unique = unique,
    unique_by = unique_by,
    name = paste0("lists(", elements$name, ")")
  )
}

#' @export
do_draw.hegel_lists <- function(generator, tc) {
  if (!is_simple(generator)) {
    return(draw_values(generator, tc))
  }
  x <- draw_simple(generator, tc)
  if (is.null(generator$elements$attrs)) {
    as.list(x)
  } else {
    lapply(seq_along(x), function(i) x[[i]])
  }
}

# Whether C can draw all the elements in one call.
is_simple <- function(generator) {
  inherits(generator$elements, "hegel_element") && is.null(generator$unique_by)
}

draw_simple <- function(generator, tc) {
  if (generator$unique) {
    draw_rows(list(generator$elements), tc, generator$size, 1L)[[1L]]
  } else {
    draw_elements(generator$elements, tc, generator$size)
  }
}

check_unique <- function(unique, unique_by) {
  check_flag(unique, "unique")
  if (is.null(unique_by)) {
    return()
  }
  if (!is.function(unique_by)) {
    invalid_argument("`unique_by` must be a function.")
  }
  if (unique) {
    invalid_argument("Give `unique` or `unique_by`, not both.")
  }
}

draw_values <- function(generator, tc) {
  unique_by <- if (generator$unique) identity else generator$unique_by
  draw_collection(
    tc,
    generator$size,
    draw = function() draw_in_span(tc, generator$elements),
    keys_of = if (!is.null(unique_by)) function(x) list(unique_by(x))
  )
}

# A list of what `draw` gives. The engine decides how many. `keys_of` gives a list of what
# must be different about each value: one with any key the same as before is dropped.
draw_collection <- function(tc, size, draw, keys_of = NULL) {
  coll <- or_stop(.Call(C_collection_new, tc$handle, size))
  on.exit(.Call(C_collection_free, coll))
  out <- seen <- list()
  while (or_stop(.Call(C_collection_more, tc$handle, coll))) {
    value <- draw()
    if (!is.null(keys_of)) {
      keys <- keys_of(value)
      if (any(vapply(seen, shares_key, NA, keys))) {
        or_stop(.Call(C_collection_reject, tc$handle, coll))
        next
      }
      seen[[length(seen) + 1L]] <- keys
    }
    # list() keeps the slot when the value is NULL.
    out[length(out) + 1L] <- list(value)
  }
  out
}

shares_key <- function(x, y) {
  for (i in seq_along(x)) {
    if (identical(x[[i]], y[[i]])) return(TRUE)
  }
  FALSE
}

#' @rdname gs_collections
#' @export
gs_tuples <- function(...) {
  gens <- check_generators(list(...))
  new_generator(
    "hegel_tuples",
    elements = gens,
    fast = length(gens) > 0L && all_elements(gens),
    specs = fixed_specs(gens),
    name = "tuples"
  )
}

#' @export
do_draw.hegel_tuples <- function(generator, tc) {
  elements <- generator$elements
  if (!generator$fast) {
    return(lapply(elements, function(g) draw_in_span(tc, g)))
  }
  out <- draw_rows(elements, tc, ONE, integer(), generator$specs)
  names(out) <- names(elements)
  out
}

check_elements <- function(x, allow_empty = TRUE) {
  # Not is.vector(), which is FALSE if there are attributes, as with OlsonNames().
  ok <- if (is.object(x)) {
    inherits(x, c("factor", "Date", "POSIXct", "difftime"))
  } else {
    (is.atomic(x) || is.list(x) || is.expression(x)) &&
      !is.null(x) &&
      is.null(dim(x))
  }
  if (!ok) {
    invalid_argument("`elements` must be a vector or list.")
  }
  if (!allow_empty && length(x) == 0L) {
    invalid_argument("`elements` must not be empty.")
  }
  x
}

#' @rdname gs_collections
#' @export
gs_permutations <- function(elements) {
  check_elements(elements)
  new_generator(
    "hegel_permutations",
    elements = elements,
    name = "permutations"
  )
}

#' @export
do_draw.hegel_permutations <- function(generator, tc) {
  n <- length(generator$elements)
  index <- seq_len(n)
  # Swapping with itself is the simplest choice, so this shrinks to the original order.
  for (i in seq_len(max(n - 1L, 0L))) {
    j <- i + draw_whole(tc, 0, n - i)
    index[c(i, j)] <- index[c(j, i)]
  }
  generator$elements[index]
}

sample_generator <- function(
  name,
  elements,
  min_size,
  max_size,
  unique,
  sorted
) {
  n <- length(check_elements(elements))
  size <- check_sizes(min_size, max_size)
  if (unique || n == 0L) {
    if (size[[1L]] > n) {
      invalid_argument("`min_size` is larger than the number of elements.")
    }
    size[[2L]] <- min(size[[2L]], n)
  }
  if (n == 0L) {
    return(gs_just(elements))
  }
  index <- gs_vectors(
    gs_integers(1L, n),
    size[[1L]],
    size[[2L]],
    unique = unique
  )
  new_generator(
    "hegel_samples",
    elements = elements,
    index = index,
    sorted = sorted,
    name = name
  )
}

#' @export
do_draw.hegel_samples <- function(generator, tc) {
  i <- do_draw(generator$index, tc)
  generator$elements[if (generator$sorted) sort(i) else i]
}

#' @rdname gs_collections
#' @export
gs_subsequences <- function(elements, min_size = 0, max_size = NULL) {
  sample_generator(
    "subsequences",
    elements,
    min_size,
    max_size,
    unique = TRUE,
    sorted = TRUE
  )
}

#' @rdname gs_collections
#' @export
gs_samples <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  replacement = TRUE
) {
  check_flag(replacement, "replacement")
  sample_generator(
    "samples",
    elements,
    min_size,
    max_size,
    unique = !replacement,
    sorted = FALSE
  )
}

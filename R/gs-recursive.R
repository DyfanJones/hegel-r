#' Nested values
#'
#' For values that contain more of the same, such as JSON, trees, or folders inside
#' folders. You give the simplest values, and a function that puts smaller values
#' together. Hegel decides how deep to go, and keeps the total size under control.
#'
#' Failures shrink towards a single leaf.
#'
#' A test takes up to a second with the default `max_leaves`, as values that grow too big
#' are thrown away and started again. For a faster test, lower it.
#'
#' @param leaf A generator for the simplest values, which have nothing inside them.
#' @param branch A function that takes a generator of smaller values, and returns a
#'   generator that puts some of them together.
#' @param max_depth The most levels of nesting.
#' @param max_leaves The most leaves in one value.
#' @return A generator.
#' @export
#' @examples
#' json <- gs_recursive(
#'   gs_one_of(gs_integers(), gs_text(max_size = 5)),
#'   function(children) gs_lists(children)
#' )
#' str(hegel_examples(json, 3))
#'
#' # Sums, such as (1 + (2 + 3))
#' sums <- gs_recursive(
#'   gs_integers(0, 9) |> gs_map(as.character),
#'   function(children) {
#'     gs_tuples(children, children) |> gs_map(\(x) sprintf("(%s + %s)", x[[1]], x[[2]]))
#'   },
#'   max_leaves = 5
#' )
#' unlist(hegel_examples(sums, 5))
gs_recursive <- function(leaf, branch, max_depth = 32, max_leaves = 100) {
  check_generator(leaf, "leaf")
  if (!is.function(branch) || !length(formals(args(branch)))) {
    invalid_argument(
      "`branch` must be a function of a generator, as in `function(children) gs_lists(children)`."
    )
  }
  if (!is_whole(max_depth) || max_depth < 0) {
    invalid_argument("`max_depth` must be a whole number that isn't negative.")
  }
  if (!is_whole(max_leaves) || max_leaves < 1) {
    invalid_argument("`max_leaves` must be a whole number that is at least 1.")
  }
  new_generator(
    "hegel_recursive",
    leaf = leaf,
    branch = branch,
    max_depth = max_depth,
    max_leaves = max_leaves,
    name = "recursive"
  )
}

#' @export
do_draw.hegel_recursive <- function(generator, tc) {
  scope <- new.env(parent = emptyenv())
  scope$recursion <- or_stop(.Call(
    C_recursion_new,
    tc$handle,
    generator$max_depth,
    generator$max_leaves
  ))
  on.exit(.Call(C_recursion_free, scope$recursion))
  scope$leaf <- generator$leaf
  scope$leaf_label <- label_of(generator$leaf$name)
  scope$branch <- generator$branch
  # What branch() gave for each depth, as making a generator takes longer than using it.
  scope$branches <- list()
  root <- new_subtree(scope, 0L)
  repeat {
    # In a list, as the value can be NULL.
    value <- tryCatch(list(draw_in_span(tc, root)), hegel_retry = identity)
    if (!inherits(value, "hegel_retry")) {
      return(value[[1L]])
    }
    # The engine has already cleared away an attempt that was finished.
    if (!value$finished) {
      or_stop(.Call(C_recursion_retry, tc$handle, scope$recursion))
    }
  }
}

# What `branch` gets: a leaf, or another branch one level down.
new_subtree <- function(scope, depth) {
  new_generator("hegel_subtree", scope = scope, depth = depth, name = "subtree")
}

#' @export
do_draw.hegel_subtree <- function(generator, tc) {
  scope <- generator$scope
  depth <- generator$depth
  step <- .Call(C_recursion_step, tc$handle, scope$recursion, depth)
  value <- if (identical(step, 0L)) {
    if (inherits(scope$leaf, "hegel_element")) {
      draw_elements(scope$leaf, tc, ONE, scope$leaf_label)
    } else {
      draw_in_span(tc, scope$leaf)
    }
  } else if (or_stop(step) < 0L) {
    retry(finished = FALSE)
  } else {
    if (length(scope$branches) <= depth) {
      scope$branches[[depth + 1L]] <- check_generator(
        scope$branch(new_subtree(scope, depth + 1L)),
        "branch()"
      )
    }
    draw_in_span(tc, scope$branches[[depth + 1L]])
  }
  if (
    depth == 0L &&
      or_stop(.Call(C_recursion_finish, tc$handle, scope$recursion)) < 0L
  ) {
    retry(finished = TRUE)
  }
  value
}

retry <- function(finished) {
  signal <- case_signal("hegel_retry")
  signal$finished <- finished
  stop(signal)
}

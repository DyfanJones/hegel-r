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

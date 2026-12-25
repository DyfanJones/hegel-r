leaves <- function(x) if (is.list(x)) sum(vapply(x, leaves, 1)) else 1
depth <- function(x) if (is.list(x)) 1 + max(0, vapply(x, depth, 1)) else 0
nested <- function(...) {
  gs_recursive(gs_integers(0, 100), function(children) gs_lists(children), ...)
}

test_that("gs_recursive() makes values of many shapes, within its limits", {
  x <- sample_of(nested(max_leaves = 20), 200)
  expect_lte(max(vapply(x, leaves, 1)), 20)
  expect_gt(max(vapply(x, leaves, 1)), 10)
  expect_gt(max(vapply(x, depth, 1)), 2)
  expect_true(any(vapply(x, is.integer, NA)))

  x <- sample_of(nested(max_depth = 2, max_leaves = 10), 200)
  expect_identical(max(vapply(x, depth, 1)), 2)
  expect_true(all(vapply(sample_of(nested(max_depth = 0), 50), is.integer, NA)))
})

test_that("it shrinks to the smallest value that fails", {
  shrunk <- function(ok) {
    message <- failure_message(
      function(tc) {
        x <- tc$draw(nested())
        stopifnot(ok(x))
      },
      print_blob = FALSE
    )
    strsplit(message, "\n")[[1]][[1]]
  }
  has <- function(x, n) if (is.list(x)) any(vapply(x, has, NA, n)) else x >= n
  # A big number anywhere is moved out of the lists around it.
  expect_identical(shrunk(function(x) !has(x, 50)), "x <- 50L")
  expect_identical(shrunk(function(x) depth(x) < 3), "x <- list(list(list()))")
  expect_identical(shrunk(function(x) leaves(x) < 3), "x <- list(0L, 0L, 0L)")
})

test_that("branches can use any generator, and leaves can be NULL", {
  sums <- gs_recursive(
    gs_integers(0, 9) |> gs_map(as.character),
    function(children) {
      gs_tuples(children, children) |>
        gs_map(\(x) sprintf("(%s + %s)", x[[1]], x[[2]]))
    },
    max_leaves = 8
  )
  x <- unlist(sample_of(sums, 100))
  expect_true(all(vapply(x, function(s) is.numeric(eval(parse(text = s))), NA)))
  expect_true(any(grepl("((", x, fixed = TRUE)))

  x <- sample_of(
    gs_recursive(gs_none(), function(children) {
      gs_lists(children, max_size = 2)
    }),
    50
  )
  expect_true(any(vapply(x, is.null, NA)))
  expect_true(any(vapply(x, is.list, NA)))
})

test_that("a failure can be reproduced", {
  test <- function(tc) {
    x <- tc$draw(nested())
    stopifnot(depth(x) < 2)
  }
  message <- failure_message(test)
  blob <- sub('.*reproduce_failure = "([^"]+)".*', "\\1", message)
  expect_error(
    hegel_test(test, reproduce_failure = blob),
    "x <- list(list())",
    fixed = TRUE
  )
})

test_that("mistakes give a clear error", {
  bad <- function(expr) expect_error(expr, class = "hegel_invalid_argument")
  bad(gs_recursive(1, function(children) gs_lists(children)))
  bad(gs_recursive(gs_integers(), gs_lists(gs_integers())))
  bad(gs_recursive(gs_integers(), function() gs_integers()))
  bad(nested(max_depth = -1))
  bad(nested(max_leaves = 0))
  bad(hegel_examples(
    gs_recursive(gs_integers(), function(children) 1),
    50,
    seed = 1
  ))
})

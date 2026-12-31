counter <- function() list(n = 0L)
add <- function(state) state$n <- state$n + 1L

test_that("a failure is shrunk to the actions that matter", {
  e <- stateful_failure(
    start = function() list(items = character(), count = 0),
    actions = list(
      add = function(state, tc) {
        item <- tc$draw(gs_text())
        state$items <- c(state$items, item)
        state$count <- state$count + 1
      },
      empty = function(state) state$items <- character(),
      look = function(state) length(state$items)
    ),
    always = function(state) stopifnot(length(state$items) == state$count)
  )
  expect_identical(
    conditionMessage(e),
    paste(
      "Step 1: add",
      "  item <- \"\"",
      "Step 2: empty",
      "Then `always` failed:",
      "length(state$items) == state$count is not TRUE",
      sep = "\n"
    )
  )
})

test_that("an action can fail", {
  e <- stateful_failure(
    start = function() list(real = integer(), expected = integer()),
    actions = list(
      push = function(state, tc) {
        x <- tc$draw(gs_integers())
        state$real <- c(state$real, x)
        state$expected <- c(state$expected, x)
      },
      pop = function(state, tc) {
        tc$assume(length(state$expected) > 0)
        # A bug: takes from the wrong end
        got <- state$real[[length(state$real)]]
        stopifnot(got == state$expected[[1]])
        state$real <- state$real[-1]
        state$expected <- state$expected[-1]
      }
    )
  )
  expect_identical(
    conditionMessage(e),
    paste(
      "Step 1: push",
      "  x <- 0L",
      "Step 2: push",
      "  x <- 1L",
      "Step 3: pop",
      "got == state$expected[[1]] is not TRUE",
      sep = "\n"
    )
  )
})

test_that("each test case starts afresh, and is limited to `steps` actions", {
  starts <- 0
  most <- 0L
  expect_null(hegel_stateful(
    start = function() {
      starts <<- starts + 1
      counter()
    },
    actions = list(add = add),
    always = function(state) most <<- max(most, state$n),
    steps = 7,
    test_cases = 30
  ))
  expect_identical(starts, 30)
  expect_identical(most, 7L)
})

test_that("the state can be drawn, returned from actions, or an environment", {
  e <- stateful_failure(
    start = function(tc) {
      state <- new.env()
      state$n <- tc$draw(gs_integers(0, 3))
      state
    },
    actions = list(add = function(state) {
      state$n <- state$n + 1L
      state
    }),
    always = list(small = function(state) stopifnot(state$n < 5))
  )
  expect_match(conditionMessage(e), "Then `always$small` failed:", fixed = TRUE)
})

test_that("`finish` runs once for every test case, and doesn't hide a failure", {
  started <- finished <- 0
  run <- function(limit) {
    started <<- finished <<- 0
    hegel_stateful(
      start = function() {
        started <<- started + 1
        counter()
      },
      actions = list(add = add),
      always = function(state) stopifnot(state$n < limit),
      finish = function(state) {
        finished <<- finished + 1
        if (state$n >= limit) stop("cleaning up")
      },
      seed = 1
    )
  }
  run(Inf)
  expect_identical(finished, started)
  expect_error(run(3), "state$n < limit is not TRUE", fixed = TRUE)
  expect_identical(finished, started)
  expect_gt(started, 1)
})

test_that("failures outside the actions say where they were", {
  message_of <- function(...) conditionMessage(stateful_failure(...))
  expect_match(
    message_of(function() list(n = -1), list(add = add), function(state) {
      stopifnot(state$n >= 0)
    }),
    "^Before any action, `always` failed:"
  )
  expect_match(
    message_of(function() stop("no start"), list(add = add)),
    "no start"
  )
  expect_match(
    message_of(counter, list(add = add), finish = function(state) {
      stop("not closed")
    }),
    "Then `finish` failed:\nnot closed",
    fixed = TRUE
  )
})

test_that("a failure can be reproduced", {
  run <- function(...) {
    hegel_stateful(
      counter,
      list(add = add),
      function(state) stopifnot(state$n < 3),
      ...
    )
  }
  e <- tryCatch(run(seed = 1), error = identity)
  expect_match(
    conditionMessage(e),
    "add this argument to hegel_stateful()",
    fixed = TRUE
  )
  blob <- sub('.*reproduce_failure = "([^"]+)".*', "\\1", conditionMessage(e))
  expect_error(run(reproduce_failure = blob), "Step 3: add", fixed = TRUE)
})

test_that("there is a warning for actions that are always skipped", {
  actions <- list(add = add, never = function(state, tc) tc$reject())
  expect_warning(
    hegel_stateful(counter, actions, seed = 1),
    "weren't tested: `never`",
    fixed = TRUE
  )
  some <- list(add = add, later = function(state, tc) tc$assume(state$n > 2))
  expect_no_warning(hegel_stateful(counter, some, seed = 1))
})

test_that("a run is one expectation, and failures give the line in the action", {
  file <- tempfile(fileext = ".R")
  on.exit(unlink(file))
  writeLines(
    c(
      "test_that('a', {",
      "  hegel_stateful(function() list(n = 0), list(add = function(state) {",
      "    state$n <- state$n + 1",
      "    expect_lt(state$n, limit)",
      "  }), seed = 1)",
      "})"
    ),
    file
  )
  run <- function(limit) {
    env <- new.env(parent = globalenv())
    env$hegel_stateful <- hegel_stateful
    env$limit <- limit
    as.list(testthat::test_file(file, reporter = "silent", env = env))[[
      1
    ]]$results
  }
  passed <- run(Inf)
  expect_length(passed, 1)
  expect_s3_class(passed[[1]], "expectation_success")
  failed <- run(3)
  expect_length(failed, 1)
  expect_identical(as.integer(failed[[1]]$srcref)[[1]], 4L)
})

test_that("mistakes give a clear error", {
  bad <- function(...) {
    expect_error(hegel_stateful(...), class = "hegel_invalid_argument")
  }
  bad(1, list(add = add))
  bad(function() 1, list(add = add))
  bad(function() list(1), list(add = add))
  bad(counter, add)
  bad(counter, list(add))
  bad(counter, list(add = add, add = add))
  bad(counter, list(add = function() 1))
  bad(counter, list())
  bad(counter, list(add = add), always = 1)
  bad(counter, list(add = add), finish = function() 1)
  bad(counter, list(add = add), steps = 0)
})

test_that("weights change how often actions are picked", {
  # The share of the actions that were `a`, out of five.
  share <- function(weights) {
    ran <- c(a = 0, b = 0, c = 0, d = 0, e = 0)
    actions <- lapply(names(ran), function(name) {
      function(state) ran[[name]] <<- ran[[name]] + 1
    })
    names(actions) <- names(ran)
    hegel_stateful(
      counter,
      actions,
      weights = weights,
      seed = 1,
      test_cases = 500
    )
    ran[["a"]] / sum(ran)
  }
  expect_gt(share(c(a = 20)), share(NULL) + 0.1)
  expect_lt(share(c(a = 0.01)), share(NULL) - 0.05)
})

test_that("bad weights are errors", {
  run <- function(weights) {
    hegel_stateful(counter, list(add = add), weights = weights)
  }
  expect_error(run(c(sub = 2)), "no action called `sub`", fixed = TRUE)
  for (bad in list(
    2,
    c(add = 0),
    c(add = Inf),
    c(add = NA_real_),
    c(add = "2")
  )) {
    expect_error(run(bad), class = "hegel_invalid_argument")
  }
})

# The message for a failing run.
run_failing <- function(actions, ...) {
  tryCatch(
    {
      hegel_stateful(counter, actions, seed = 1, ...)
      NULL
    },
    error = conditionMessage
  )
}

test_that("a failure without draws isn't run thousands of times", {
  failed <- finished <- 0
  message <- run_failing(
    list(add = function(state) {
      state$n <- state$n + 1
      if (state$n >= 3) {
        failed <<- failed + 1
        stop("too many")
      }
    }),
    finish = function(state) finished <<- finished + 1
  )
  # Without this, it is about 2,000.
  expect_lt(failed, 100)
  expect_match(message, "Step 3: add\ntoo many", fixed = TRUE)
  # The state is still cleaned up each time.
  expect_gt(finished, 1000)
})

test_that("different failures without draws are kept apart", {
  actions <- list(
    add = function(state) {
      state$n <- state$n + 1
      if (state$n >= 3) stop("too many")
    },
    take = function(state) {
      state$n <- state$n - 1
      if (state$n <= -2) stop("too few")
    }
  )
  message <- run_failing(actions, report_multiple_failures = TRUE)
  expect_match(message, "Step 3: add\ntoo many", fixed = TRUE)
  expect_match(message, "Step 2: take\ntoo few", fixed = TRUE)
})

test_that("failures that depend on a draw are always run", {
  drawn <- integer()
  message <- run_failing(list(add = function(state, tc) {
    x <- tc$draw(gs_integers(0, 1000))
    if (x >= 10) {
      drawn <<- c(drawn, x)
      stop("too big")
    }
  }))
  expect_match(message, "x <- 10L", fixed = TRUE)
  expect_gt(length(unique(drawn)), 1)
})

test_that("a failure in `finish` isn't taken for one in the last action", {
  ends <- integer()
  message <- run_failing(
    list(add = add),
    finish = function(state) {
      ends <<- c(ends, state$n)
      stopifnot(state$n < 1)
    }
  )
  expect_match(message, "Step 1: add")
  expect_gt(max(ends), 1)
})

test_that("Hegel still notices a failure that stops happening", {
  ran <- 0
  message <- run_failing(list(add = function(state) {
    ran <<- ran + 1
    if (ran <= 8) stop("sometimes")
  }))
  expect_match(message, "unconfirmed failure")
})

test_that("a failure isn't reused if the same actions have passed", {
  tc <- new_test_case()
  tc$wants_output <- FALSE
  case <- tc$state
  case$path <- c(1L, 2L)
  for (i in 1:60) {
    remember_failure(tc, list(status = STATUS_FAILED))
  }
  expect_error(repeat_failure(tc), class = "hegel_known_failure")
  remember_pass(tc)
  expect_null(repeat_failure(tc))
  for (i in 1:60) {
    remember_failure(tc, list(status = STATUS_FAILED))
  }
  expect_null(repeat_failure(tc))
})

test_that("a check that returns FALSE is a failure", {
  msg <- conditionMessage(stateful_failure(
    counter,
    list(add = add),
    always = list(small = function(state) state$n < 2)
  ))
  expect_match(msg, "Step 2: add\nThen `always$small` failed:", fixed = TRUE)
  expect_match(msg, "`always$small` returned `FALSE`", fixed = TRUE)
})

test_that("each check that returns FALSE is a failure of its own", {
  msg <- conditionMessage(stateful_failure(
    counter,
    list(add = add, take = function(state) state$n <- state$n - 1L),
    always = list(
      small = function(state) state$n < 2,
      large = function(state) state$n > -2
    ),
    report_multiple_failures = TRUE
  ))
  expect_match(msg, "2 distinct failures")
})

test_that("actions and `finish` can return FALSE", {
  expect_no_error(hegel_stateful(
    counter,
    list(look = function(state) state$n > 5),
    finish = function(state) state$n > 5,
    test_cases = 5
  ))
})

random_state <- function() {
  list(
    seed = get0(".Random.seed", globalenv(), inherits = FALSE),
    kind = RNGkind()
  )
}

test_that("the user's random state is restored", {
  withr::local_preserve_seed()
  starts <- list(
    "no seed" = function() {
      set.seed(42, "default", "default", "default")
      rm(".Random.seed", envir = globalenv())
    },
    "a seed" = function() set.seed(42, "default", "default", "default"),
    "another kind" = function() {
      suppressWarnings(set.seed(42, "Wichmann-Hill", sample.kind = "Rounding"))
    }
  )
  tests <- list(
    "random numbers" = function(tc) rnorm(tc$draw(gs_integers(1, 3))),
    "a change of kind" = function(tc) {
      tc$draw(gs_integers())
      set.seed(4, "Super-Duper", "Box-Muller", "Rejection")
    },
    "a failure" = function(tc) {
      rnorm(tc$draw(gs_integers(1, 3)))
      stop("failed")
    }
  )
  for (start in names(starts)) {
    for (test in names(tests)) {
      starts[[start]]()
      before <- random_state()
      try(hegel_test(tests[[test]], test_cases = 5), silent = TRUE)
      after <- random_state()
      expect_identical(after, before, info = paste(start, "and", test))
    }
  }
})

test_that("the state is restored after leaving a test early", {
  withr::local_seed(42)
  before <- random_state()
  tryCatch(
    hegel_test(function(tc) {
      rnorm(1)
      signalCondition(structure(
        class = c("leave", "condition"),
        list(message = "", call = NULL)
      ))
    }),
    leave = identity
  )
  expect_identical(random_state(), before)
})

test_that("hegel_stateful() restores the state too", {
  withr::local_seed(42)
  before <- random_state()
  hegel_stateful(
    function() list(n = 0),
    list(add = function(state) state$n <- runif(1)),
    test_cases = 5
  )
  expect_identical(random_state(), before)
})

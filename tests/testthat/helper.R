# Run a test that should fail, and return the condition.
failure <- function(...) {
  e <- tryCatch(hegel_test(..., seed = 1), error = identity)
  if (!inherits(e, "error")) {
    stop("The test did not fail.")
  }
  e
}
failure_message <- function(...) conditionMessage(failure(...))

sample_of <- function(generator, n = 300) hegel_examples(generator, n, seed = 1)

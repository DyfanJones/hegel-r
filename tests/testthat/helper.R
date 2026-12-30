# Run a test that should fail, and return the condition.
failure <- function(...) error_from(hegel_test(..., seed = 1))
stateful_failure <- function(...) {
  error_from(hegel_stateful(..., seed = 1, print_blob = FALSE))
}
error_from <- function(expr) {
  e <- tryCatch(expr, error = identity)
  if (!inherits(e, "error")) {
    stop("The test did not fail.")
  }
  e
}
failure_message <- function(...) conditionMessage(failure(...))

sample_of <- function(generator, n = 300) hegel_examples(generator, n, seed = 1)

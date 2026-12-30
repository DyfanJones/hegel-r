#' See what a generator makes
#'
#' For trying generators out. Don't use it to get data for a test, as it can't be
#' shrunk.
#'
#' @param generator A generator.
#' @param n Number of values.
#' @param seed A whole number for the same values each time.
#' @return A list of up to `n` values. There can be fewer if the generator has few
#'   possible values, or rejects many.
#' @export
#' @examples
#' hegel_examples(gs_integers(1, 100), 5)
hegel_examples <- function(generator, n = 10, seed = NULL) {
  check_generator(generator, "generator")
  settings <- hegel_settings(
    test_cases = n,
    seed = seed,
    phases = "generate",
    suppress_health_check = "all",
    verbosity = "quiet",
    show_statistics = FALSE
  )
  run <- .Call(C_run_start, resolve_settings(settings), NULL)
  on.exit(.Call(C_run_free, run))
  tc <- new_test_case()
  out <- list()
  while (.Call(C_next_case, run, tc)) {
    status <- tryCatch(
      {
        out[length(out) + 1L] <- list(draw_in_span(tc, generator))
        STATUS_VALID
      },
      hegel_stop_test = function(e) STATUS_OVERRUN,
      hegel_assume_failed = function(e) STATUS_INVALID
    )
    .Call(C_case_done, tc$handle, status, NULL)
  }
  out
}

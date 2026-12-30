run_explicit <- function(test_fn, cases, all_failures) {
  if (!is.list(cases) || !all(vapply(cases, is.list, NA))) {
    invalid_argument("`explicit_test_cases` must be a list of lists.")
  }
  draws <- find_draws(test_fn)
  failures <- list()
  runner <- new_runner(test_fn)
  for (values in cases) {
    source <- explicit_source(values)
    result <- runner$with_handlers(runner$run(new_test_case(draws, source)))
    if (result$status == STATUS_FAILED) {
      failures[[result$origin]] <- list(
        condition = result$condition,
        before = source$notes(),
        after = NULL
      )
      if (!all_failures) break
    } else {
      source$finish()
    }
  }
  runner$raise_warnings()
  failures
}

# Stands in for the engine: gives each draw a value from the list, and keeps the notes.
explicit_source <- function(values) {
  notes <- character()
  nms <- names(values)
  if (is.null(nms)) {
    nms <- character(length(values))
  }
  used <- logical(length(values))
  list(
    take = function(name) {
      i <- which(!used & nms == name)
      if (!length(i)) {
        i <- which(!used & nms == "")
      }
      if (!length(i)) {
        invalid_argument(
          "The explicit test case has no value for the draw `",
          name,
          "`."
        )
      }
      used[[i[[1L]]]] <<- TRUE
      values[[i[[1L]]]]
    },
    note = function(text) notes <<- c(notes, text),
    notes = function() notes,
    finish = function() {
      if (!all(used)) {
        left <- nms[!used][[1L]]
        invalid_argument(
          "The explicit test case has a value that was never drawn",
          if (nzchar(left)) paste0(": `", left, "`"),
          "."
        )
      }
    }
  )
}

#' Attach generators to a property with a decorator
#'
#' `given()` is another way to write [check_property()], using the `%@%` operator
#' from the [adorn](https://github.com/DyfanJones/adorn) package. The decorated
#' function takes no arguments; call it to check the property.
#'
#' @inheritParams check_property
#' @return A decorator.
#' @export
#' @examplesIf requireNamespace("adorn", quietly = TRUE)
#' library(adorn)
#'
#' rev_twice <- given(x = gen_integer(len = c(0, 20))) %@%
#'   function(x) stopifnot(identical(rev(rev(x)), x))
#'
#' rev_twice()
given <- function(..., .tests = getOption("hegel.tests", 100), .seed = default_seed(),
                  .reproduce = NULL, .all_failures = FALSE) {
  if (!requireNamespace("adorn", quietly = TRUE)) {
    stop(
      "`given()` needs the adorn package. Install it with ",
      "`pak::pak(\"DyfanJones/adorn\")`, or use `check_property()`.",
      call. = FALSE
    )
  }
  gens <- list(...)
  # Options are read when the property is checked, not when it is defined.
  force(.reproduce)
  force(.all_failures)
  adorn::decorator(
    function(f) {
      check_gens(gens, f)
      function() {
        do.call(
          check_property,
          c(list(f), gens, list(
            .tests = .tests, .seed = .seed, .reproduce = .reproduce,
            .all_failures = .all_failures
          ))
        )
      }
    },
    name = "given",
    formals = "replace"
  )
}

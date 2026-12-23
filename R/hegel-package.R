#' @keywords internal
#' @section Options:
#' * `hegel.tests`: default number of test cases per property (100).
#' * `hegel.seed`: default seed. See [check_property()].
"_PACKAGE"

#' @useDynLib hegel, .registration = TRUE
NULL

#' Version of the Hegel engine
#'
#' Reproduce codes only work with the engine version that made them.
#'
#' @return A string.
#' @export
#' @examples
#' hegel_version()
hegel_version <- function() .Call(C_engine_version)

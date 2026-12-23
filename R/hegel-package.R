#' @keywords internal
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
#' engine_version()
engine_version <- function() .Call(C_engine_version)

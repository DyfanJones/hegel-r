# Run a property that should fail, and return its message.
failure_message <- function(...) {
  e <- tryCatch(check_property(..., .seed = 1), hegel_falsified = identity)
  if (!inherits(e, "hegel_falsified")) stop("The property did not fail.")
  conditionMessage(e)
}

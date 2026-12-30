# Fix R's random numbers until the calling function exits.
local_rng <- function(frame = parent.frame()) {
  old <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  restore <- function() {
    if (is.null(old)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old, envir = globalenv())
    }
  }
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = frame)
  set.seed(1L)
  rng$first <- globalenv()$.Random.seed
}

rng <- new.env(parent = emptyenv())

# Checking is quicker than setting the seed.
reset_rng <- function() {
  if (used_rng()) set.seed(1L)
}

used_rng <- function() !identical(globalenv()$.Random.seed, rng$first)

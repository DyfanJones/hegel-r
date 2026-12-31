# Fix R's random numbers until the calling function exits.
local_rng <- function(frame = parent.frame()) {
  kinds <- RNGkind()
  withr::local_preserve_seed(.local_envir = frame)
  # withr doesn't restore these if there was no seed. This runs first, as it makes a seed.
  withr::defer(
    # R warns about some kinds.
    suppressWarnings(RNGkind(kinds[[1L]], kinds[[2L]], kinds[[3L]])),
    envir = frame
  )
  set.seed(1L)
  rng$first <- globalenv()$.Random.seed
}

rng <- new.env(parent = emptyenv())

# Checking is quicker than setting the seed.
reset_rng <- function() {
  if (used_rng()) set.seed(1L)
}

used_rng <- function() !identical(globalenv()$.Random.seed, rng$first)

# Which test a run belongs to. The engine uses the name to give each test inputs of its own
# when they are fixed, and to find failures it has saved. The place goes in its run logs.

# Only the first of these runs in a test has its plain name. Later ones are numbered.
last_test <- new.env(parent = emptyenv())

name_test <- function(handle, settings) {
  test <- find_test()
  key <- settings$values["database_key"]
  if (is.na(key)) {
    key <- test$key
    if (!is.null(key)) {
      engine_call(.Call(C_settings_set, handle, "database_key", key))
    } else if (!settings$values["database"] %in% c(NA, "disabled")) {
      warning(
        "Failures won't be saved, as this test has no name. Put it in `test_that()`, ",
        "or set `database_key`.",
        call. = FALSE
      )
    }
  }
  if (!is.null(test$name)) {
    .Call(C_settings_set_location, handle, test$file, test$line, test$name)
  }
}

# The name of the test that is running, from the calls that led here:
# * in testthat, its description, after that of any describe() around it
# * otherwise, the user's function that it is in, as in `test_sort <- function() ...`
# * otherwise, its line, if it is in a file
find_test <- function() {
  calls <- sys.calls()
  frames <- sys.frames()
  functions <- lapply(seq_along(calls), sys.function)
  is_run <- vapply(
    functions,
    function(f) identical(f, hegel_test) || identical(f, hegel_stateful),
    NA
  )
  run <- which(is_run)
  run <- if (length(run)) max(run) else length(calls)

  before <- seq_len(run - 1L)
  tests <- before[vapply(functions[before], is_testthat_test, NA)]
  if (length(tests)) {
    frame <- max(tests)
    name <- test_description(functions[tests], frames[tests])
    # Not the line in a helper that the test calls.
    place <- find_place(calls[seq(frame + 1L, run)])
  } else {
    own <- before[vapply(functions[before], is_users, NA)]
    frame <- if (length(own)) max(own)
    head <- if (length(own)) calls[[frame]][[1L]]
    name <- if (is.name(head)) as.character(head) else ""
    place <- find_place(rev(calls[seq_len(run)]))
  }
  if (!nzchar(name)) {
    if (!nzchar(place$file)) {
      return(NULL)
    }
    name <- paste("line", place$line)
    frame <- NULL
  }

  n <- if (is.null(frame)) 1L else count_run(frames[[frame]])
  if (n > 1L) {
    name <- paste0(name, " #", n)
  }
  # Without the folder, so that the key is the same on every machine.
  key <- paste0(basename(place$file), "::", name)
  list(key = key, name = name, file = place$file, line = place$line)
}

# The text given to each of these calls, from the outermost in, as one name.
test_description <- function(functions, frames) {
  out <- ""
  for (i in seq_along(functions)) {
    text <- get0(names(formals(functions[[i]]))[[1L]], frames[[i]])
    text <- if (is.character(text) && length(text) == 1L) enc2utf8(text) else ""
    # Some versions of testthat put describe()'s text in it()'s already.
    out <- if (!nzchar(out) || startsWith(text, out)) {
      text
    } else {
      paste0(out, ": ", text)
    }
  }
  out
}

# Whether this is the first run in a test, the second, and so on.
count_run <- function(frame) {
  last_test$n <- if (identical(last_test$frame, frame)) last_test$n + 1L else 1L
  last_test$frame <- frame
  last_test$n
}

# test_that(), describe() or it(). describe() makes an it() of its own, so there is no
# single function to compare with.
is_testthat_test <- function(f) {
  !is.primitive(f) &&
    length(formals(f)) == 2L &&
    names(formals(f))[[1L]] %in% c("desc", "description") &&
    names(formals(f))[[2L]] == "code" &&
    environmentName(topenv(environment(f))) == "testthat"
}

is_users <- function(f) {
  is.function(f) &&
    !is.primitive(f) &&
    identical(topenv(environment(f)), globalenv())
}

# The first of these calls that R knows the source of.
find_place <- function(calls) {
  for (call in calls) {
    srcref <- attr(call, "srcref")
    file <- attr(srcref, "srcfile")$filename
    # Code typed at the console has a file name like "<text>", or none.
    if (
      length(file) == 1L &&
        nzchar(file) &&
        !startsWith(file, "<") &&
        !identical(dirname(file), testthat_source())
    ) {
      return(list(file = enc2utf8(file), line = as.integer(srcref)[[1L]]))
    }
  }
  list(file = "", line = 0L)
}

# If testthat was installed with its source, its own calls have places too. This is the
# folder they are in, which can be anywhere, or NULL.
testthat_source <- function() {
  if (!isNamespaceLoaded("testthat")) {
    return(NULL)
  }
  srcref <- attr(asNamespace("testthat")$test_that, "srcref")
  file <- attr(srcref, "srcfile")$filename
  if (length(file) == 1L) dirname(file)
}

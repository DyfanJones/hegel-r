test_that("gs_anything() makes every kind of data", {
  x <- sample_of(gs_anything(), 1000)
  has <- function(test) any(vapply(x, test, NA))
  expect_true(has(is.null))
  for (type in c(
    "logical",
    "integer",
    "numeric",
    "character",
    "raw",
    "factor",
    "Date",
    "POSIXct",
    "list",
    "data.frame",
    "matrix",
    "function"
  )) {
    expect_true(has(function(v) inherits(v, type)), label = type)
  }
  is_vector <- function(v) is.atomic(v) && !is.null(v)
  expect_true(has(function(v) is_vector(v) && length(v) == 0))
  expect_true(has(function(v) is_vector(v) && anyNA(v)))
  expect_true(has(function(v) is.list(v) && any(vapply(v, is.list, NA))))
  expect_true(has(function(v) anyDuplicated(names(v)) > 0))
  expect_true(has(function(v) is.data.frame(v) && nrow(v) == 0 && ncol(v) > 0))
  expect_true(has(function(v) is.data.frame(v) && nrow(v) > 0 && ncol(v) == 0))
  has_column <- function(test) {
    has(function(v) is.data.frame(v) && any(vapply(v, test, NA)))
  }
  expect_true(has_column(is.data.frame))
  expect_true(has_column(is.matrix))
  expect_true(has(function(v) is.character(v) && any(Encoding(v) == "latin1")))
})

test_that("its data frames are valid", {
  frames <- Filter(is.data.frame, sample_of(gs_anything(), 500))
  expect_true(all(vapply(
    frames,
    function(df) all(vapply(df, NROW, 1L) == nrow(df)),
    NA
  )))
  expect_silent(
    for (df in frames) {
      df[rev(seq_len(nrow(df))), , drop = FALSE]
    }
  )
})

test_that("it shrinks to something simple", {
  shrunk <- function(ok) {
    message <- failure_message(
      function(tc) {
        x <- tc$draw(gs_anything())
        stopifnot(ok(x))
      },
      print_blob = FALSE
    )
    strsplit(message, "\n")[[1]][[1]]
  }
  expect_identical(shrunk(function(x) !is.null(x)), "x <- NULL")
  expect_identical(shrunk(function(x) !is.data.frame(x)), "x <- data.frame()")
  expect_identical(
    shrunk(function(x) !is.matrix(x)),
    "x <- matrix(logical(0), nrow = 0, ncol = 0)"
  )
})

test_that("values can be pasted back into R", {
  values <- c(
    sample_of(gs_anything(), 1000),
    list(
      list(
        a = 1L,
        "b c" = as.Date("2026-01-01"),
        list(NULL, "x\u0001\U{0393b7}")
      ),
      c(a = "\u0001\U{0393b7}", b = NA),
      c(a = "x"),
      matrix("\u0001\U{0393b7}"),
      matrix(list(1, 2)),
      "\U0001f600\u0080",
      list("\U0001f600", "\U0001f600\n"),
      structure(list(1, "\u0001\U{0393b7}"), names = c("", "")),
      list(),
      data.frame(row.names = 1:3)
    )
  )
  codes <- vapply(values, format_value, "")
  same <- Map(
    function(code, value) {
      back <- tryCatch(
        eval(parse(text = code, keep.source = FALSE)),
        error = identity
      )
      isTRUE(all.equal(
        back,
        value,
        tolerance = 1e-14,
        check.environment = FALSE
      ))
    },
    codes,
    values
  )
  # On Apple silicon, R reads the largest number as Inf.
  largest <- grepl("1.7976931348623157e+308", codes, fixed = TRUE)
  expect_identical(codes[!unlist(same) & !largest], character())
})

test_that("lists are written with their elements in readable form", {
  expect_identical(
    format_value(list(day = as.Date("2026-01-01"), "a b" = 1L)),
    "list(day = as.Date(\"2026-01-01\"), \"a b\" = 1L)"
  )
  expect_identical(
    format_value(list(data.frame(x = 1:2), 1)),
    "list(\n  data.frame(\n    x = 1:2\n  ),\n  1\n)"
  )
})

test_that("data frames inside data frames are written with their columns in readable form", {
  df <- data.frame(id = 1:2)
  df$inner <- data.frame(day = as.Date("2026-01-01") + 0:1)
  expect_identical(
    format_value(df),
    paste(
      "structure(list(",
      "  id = 1:2,",
      "  inner = data.frame(",
      "    day = as.Date(c(\"2026-01-01\", \"2026-01-02\"))",
      "  )",
      "), class = \"data.frame\", row.names = 1:2)",
      sep = "\n"
    )
  )
  expect_identical(eval(parse(text = format_value(df))), df)
})

test_that("a rounding error in a number doesn't count as a difference", {
  expect_true(same_value(1 + .Machine$double.eps, 1))
  expect_false(same_value(1 + 1e-10, 1))
  time <- as.POSIXct("2026-01-01", tz = "UTC")
  expect_false(same_value(time + 1e-6, time))
})

test_that("any vector, list or data frame can be limited", {
  vectors <- sample_of(gs_any_vector(1, 3, allow_na = FALSE), 500)
  expect_setequal(lengths(vectors), 1:3)
  expect_true(all(vapply(vectors, is.atomic, NA)))
  plain <- Filter(function(x) !is.double(x) || is.object(x), vectors)
  expect_false(any(vapply(plain, anyNA, NA)))
  expect_true(any(vapply(sample_of(gs_any_vector()), anyNA, NA)))

  lists <- sample_of(gs_any_list(2, 3))
  expect_true(all(vapply(lists, is.list, NA)))
  expect_setequal(lengths(lists), 2:3)

  frames <- sample_of(gs_any_data_frame(1, 2))
  expect_true(all(vapply(frames, is.data.frame, NA)))
  expect_setequal(vapply(frames, nrow, 1L), 1:2)
  nested <- function(x) any(vapply(x, function(v) length(dim(v)) > 0, NA))
  expect_false(any(vapply(frames, nested, NA)))
  frames <- sample_of(gs_any_data_frame(nested = TRUE))
  expect_true(any(vapply(frames, nested, NA)))

  expect_error(gs_any_vector(3, 1), class = "hegel_invalid_argument")
  expect_error(gs_any_data_frame(-1), class = "hegel_invalid_argument")
})

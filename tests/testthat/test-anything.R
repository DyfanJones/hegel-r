test_that("gs_anything() makes every kind of data", {
  x <- sample_of(gs_anything(), 1000)
  has <- function(test) any(vapply(x, test, NA))
  expect_true(has(is.null))
  for (type in c("logical", "integer", "numeric", "character", "raw", "factor", "Date", "POSIXct",
                 "list", "data.frame", "matrix", "function")) {
    expect_true(has(function(v) inherits(v, type)), label = type)
  }
  is_vector <- function(v) is.atomic(v) && !is.null(v)
  expect_true(has(function(v) is_vector(v) && length(v) == 0))
  expect_true(has(function(v) is_vector(v) && anyNA(v)))
  expect_true(has(function(v) is.list(v) && any(vapply(v, is.list, NA))))
  expect_true(has(function(v) anyDuplicated(names(v)) > 0))
  expect_true(has(function(v) is.data.frame(v) && nrow(v) == 0 && ncol(v) > 0))
  expect_true(has(function(v) is.data.frame(v) && nrow(v) > 0 && ncol(v) == 0))
})

test_that("its data frames are valid", {
  frames <- Filter(is.data.frame, sample_of(gs_anything(), 500))
  expect_true(all(vapply(frames, function(df) all(lengths(df) == nrow(df)), NA)))
  expect_silent(for (df in frames) df[rev(seq_len(nrow(df))), , drop = FALSE])
})

test_that("it shrinks to something simple", {
  shrunk <- function(ok) {
    message <- failure_message(function(tc) {
      x <- tc$draw(gs_anything())
      stopifnot(ok(x))
    }, print_blob = FALSE)
    strsplit(message, "\n")[[1]][[1]]
  }
  expect_identical(shrunk(function(x) !is.null(x)), "x <- NULL")
  expect_identical(shrunk(function(x) !is.data.frame(x)), "x <- data.frame()")
  expect_identical(shrunk(function(x) !is.matrix(x)), "x <- matrix(logical(0), nrow = 0, ncol = 0)")
})

test_that("values can be pasted back into R", {
  values <- c(sample_of(gs_anything(), 1000), list(
    list(a = 1L, "b c" = as.Date("2026-01-01"), list(NULL, "x\u0001\U{0393b7}")),
    c(a = "\u0001\U{0393b7}", b = NA), c(a = "x"), matrix("\u0001\U{0393b7}"), matrix(list(1, 2)),
    "\U0001f600\u0080", list("\U0001f600", "\U0001f600\n"),
    structure(list(1, "\u0001\U{0393b7}"), names = c("", "")), list(), data.frame(row.names = 1:3)
  ))
  codes <- vapply(values, format_value, "")
  same <- Map(function(code, value) {
    back <- tryCatch(eval(parse(text = code, keep.source = FALSE)), error = identity)
    isTRUE(all.equal(back, value, tolerance = 0, check.environment = FALSE))
  }, codes, values)
  expect_identical(codes[!unlist(same)], character())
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

test_that("numbers that R would misread are written exactly", {
  x <- c(a = 0.5, b = 1.7588528042375448e+154, NA, Inf, -5e-324)
  # As on Apple silicon, where the second is misread.
  code <- double_code(x, function(code) if (grepl("e+154", code, fixed = TRUE)) 0 else eval(parse(text = code)))
  expect_match(code, "^c\\(a = 0\\.5, b = 0x1\\.[0-9a-f]+p\\+[0-9]+, ")
  expect_identical(eval(parse(text = code)), x)
  expect_identical(double_code(1.5, function(code) 0), "0x1.8p+0")
  expect_null(double_code(c(1, NaN, NA)))

  extreme <- sample_of(gs_doubles(allow_nan = FALSE), 1000)
  back <- lapply(extreme, function(value) eval(parse(text = format_value(value))))
  expect_identical(back, extreme)
})

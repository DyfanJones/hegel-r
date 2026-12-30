many <- function(g, n = 40) sample_of(gs_vectors(g, n, n), 50)

test_that("factors", {
  x <- sample_of(gs_factors(c("b", "a"), allow_na = TRUE))
  expect_true(all(vapply(x, is.factor, NA)))
  expect_true(all(vapply(x, function(f) identical(levels(f), c("b", "a")), NA)))
  expect_setequal(vapply(x, as.character, ""), c("a", "b", NA))
  v <- sample_of(gs_vectors(gs_factors(1:3, ordered = TRUE), max_size = 3))
  expect_true(all(vapply(v, is.ordered, NA)) && 0L %in% lengths(v))
})

test_that("dates respect limits, weekdays and months", {
  x <- do.call(c, many(gs_dates("2026-03-01", as.Date("2026-04-15"))))
  expect_s3_class(x, "Date")
  expect_true(all(x >= as.Date("2026-03-01") & x <= as.Date("2026-04-15")))
  expect_true(all(as.double(x) %% 1 == 0))
  lt <- as.POSIXlt(do.call(
    c,
    many(gs_dates(weekdays = 6:7, months = c(2, 12)))
  ))
  expect_setequal(lt$wday, c(6, 0))
  expect_setequal(lt$mon + 1, c(2, 12))
  expect_true(anyNA(unlist(many(gs_dates(allow_na = TRUE)))))
})

test_that("our calendar arithmetic matches R's", {
  ends <- as.Date(c(
    "0001-01-01",
    "1600-02-29",
    "1899-12-31",
    "1900-03-01",
    "1969-12-31",
    "1970-01-01",
    "2000-02-29",
    "2100-02-28",
    "9999-12-31"
  ))
  for (i in seq_along(ends)) {
    expect_equal(sample_of(gs_dates(ends[i], ends[i]), 1)[[1]], ends[i])
  }
})

test_that("leap days turn up", {
  x <- as.POSIXlt(do.call(c, many(gs_dates("1950-01-01", "2050-01-01"), 100)))
  expect_gt(mean(x$mon == 1 & x$mday == 29), 1 / 1461)
})

test_that("date-times", {
  x <- do.call(
    c,
    many(gs_datetimes("2026-01-01", "2026-01-02 12:00", tz = "Europe/London"))
  )
  expect_s3_class(x, "POSIXct")
  expect_equal(attr(x, "tzone"), "Europe/London")
  expect_true(all(x >= as.POSIXct("2026-01-01", tz = "Europe/London")))
  expect_true(all(x <= as.POSIXct("2026-01-02 12:00", tz = "Europe/London")))
  expect_true(all(as.double(x) %% 1 == 0))
  hours <- unlist(many(gs_datetimes(precision = "hours")))
  expect_true(all(hours %% 3600 == 0))
})

test_that("data frames", {
  g <- gs_data_frames(
    id = gs_vectors(gs_integers(1, 50), unique = TRUE),
    f = gs_factors(c("a", "b")),
    d = gs_dates(),
    t = gs_datetimes(tz = "Asia/Tokyo"),
    s = gs_text(max_size = 3, allow_na = TRUE),
    m = gs_vectors(gs_map(gs_integers(), as.character), ptype = character()),
    max_rows = 6
  )
  x <- sample_of(g, 200)
  expect_true(all(vapply(x, is.data.frame, NA)))
  rows <- vapply(x, nrow, 1L)
  expect_setequal(rows, 0:6)
  types <- lapply(x, function(df) lapply(df, class))
  expect_length(unique(types), 1)
  expect_equal(types[[1]]$t, c("POSIXct", "POSIXt"))
  expect_true(all(vapply(
    x,
    function(df) identical(attr(df$t, "tzone"), "Asia/Tokyo"),
    NA
  )))
  expect_false(any(vapply(x, function(df) anyDuplicated(df$id), 1L) > 0))
  expect_identical(levels(x[[which(rows == 0)[[1]]]]$f), c("a", "b"))
  # They behave like any other data frame.
  expect_equal(nrow(do.call(rbind, x)), sum(rows))
  expect_true(all(
    vapply(
      sample_of(gs_data_frames(a = gs_booleans(), min_rows = 2)),
      nrow,
      1L
    ) >=
      2
  ))
})

test_that("drawing rows in C and in R gives the same data frames", {
  fast <- gs_data_frames(
    a = gs_vectors(gs_integers(1, 9, allow_na = TRUE), unique = TRUE),
    b = gs_dates(weekdays = 1:3),
    c = gs_text(max_size = 3),
    d = gs_vectors(gs_doubles(allow_na = TRUE), unique = TRUE),
    e = gs_factors(c("x", "y")),
    f = gs_datetimes("2026-01-01", "2027-01-01")
  )
  expect_true(fast$fast)
  slow <- fast
  slow$fast <- FALSE
  expect_identical(sample_of(fast, 100), sample_of(slow, 100))
})

test_that("unique vectors", {
  x <- sample_of(gs_vectors(
    gs_text(max_size = 1, codec = "ascii"),
    unique = TRUE
  ))
  expect_false(any(vapply(x, anyDuplicated, 1L) > 0))
  x <- sample_of(gs_vectors(gs_booleans(allow_na = TRUE), unique = TRUE))
  expect_setequal(lengths(x), 0:3)
  x <- sample_of(gs_vectors(gs_sampled_from(1:3), unique = TRUE))
  expect_setequal(lengths(x), 0:3)
  expect_error(
    hegel_test(
      function(tc) {
        tc$draw(gs_vectors(gs_booleans(), min_size = 3, unique = TRUE))
      },
      seed = 1
    ),
    class = "hegel_run_error"
  )
})

test_that("data frames shrink to the rows that matter", {
  g <- gs_data_frames(
    id = gs_integers(0, 1000),
    value = gs_doubles(0, 100, allow_na = TRUE)
  )
  shown <- function(fn) {
    sub("\nEND$", "", failure_message(fn, print_blob = FALSE))
  }
  expect_equal(
    shown(function(tc) {
      df <- tc$draw(g)
      if (anyNA(df$value)) stop("END")
    }),
    "df <- data.frame(\n  id = 0L,\n  value = NA_real_\n)"
  )
  expect_equal(
    shown(function(tc) {
      df <- tc$draw(g)
      if (anyDuplicated(df$id)) stop("END")
    }),
    "df <- data.frame(\n  id = c(0L, 0L),\n  value = c(0, 0)\n)"
  )
})

test_that("values are shown as code that gives the same value", {
  round_trip <- function(x, code = NULL) {
    shown <- format_value(x)
    if (!is.null(code)) {
      expect_equal(shown, code)
    }
    expect_equal(eval(parse(text = shown)), x)
  }
  round_trip(as.Date("2024-02-29"), 'as.Date("2024-02-29")')
  round_trip(as.Date(c("0001-01-01", NA)), 'as.Date(c("0001-01-01", NA))')
  round_trip(as.Date(character()), "as.Date(character(0))")
  round_trip(as.Date(0.5))
  round_trip("\u00a0", '"\\u00a0"')
  round_trip(c("a", "\u00e9 \u200b", NA))
  round_trip("a\n\t\"\\\u0001\u00a0\U0001F600'")
  round_trip(data.frame(a = c("\u00e9", "x")))
  latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
  shown <- format_value(c(latin1, "x"))
  expect_match(shown, 'iconv(', fixed = TRUE)
  expect_equal(Encoding(eval(parse(text = shown))), c("latin1", "unknown"))
  round_trip(
    as.POSIXct("2026-07-01 12:30:05", tz = "Europe/London"),
    'as.POSIXct("2026-07-01 12:30:05", tz = "Europe/London")'
  )
  round_trip(as.POSIXct(c(0, NA, 0.25), origin = "1970-01-01", tz = "UTC"))
  # The hour that happens twice when the clocks go back.
  round_trip(as.POSIXct(
    1792890000 + 0:3 * 1800,
    origin = "1970-01-01",
    tz = "Europe/London"
  ))
  round_trip(
    factor("a", levels = c("a", "b")),
    'factor("a", levels = c("a", "b"))'
  )
  round_trip(factor(c("a", NA), levels = "a", ordered = TRUE))
  round_trip(data.frame(a = 1:2, `b c` = c("x", NA), check.names = FALSE))
  round_trip(data.frame(a = integer(), b = as.Date(character())))
  round_trip(data.frame(a = 1:2, row.names = c("x", "y")))
  round_trip(data.frame(a = 1L)[, FALSE])
})

test_that("bad arguments are reported when the generator is made", {
  bad <- function(expr, msg) {
    expect_error(expr, msg, class = "hegel_invalid_argument")
  }
  bad(gs_factors(c("a", "a")), "different values")
  bad(gs_factors(character()), "different values")
  bad(gs_dates("2026-02-01", "2026-01-01"), "later than")
  bad(gs_dates("not a date"), "single date")
  bad(gs_dates(weekdays = 0), "from 1 to 7")
  bad(gs_dates("2026-01-05", "2026-01-06", weekdays = 7), "weekday")
  bad(gs_datetimes(precision = "years"), "precision")
  bad(
    gs_datetimes(
      "2026-01-01 00:00:01",
      "2026-01-01 00:00:02",
      precision = "hours"
    ),
    "."
  )
  bad(gs_data_frames(), "different name")
  bad(gs_data_frames(gs_integers()), "different name")
  bad(gs_data_frames(x = 1), "must be a generator")
  bad(gs_data_frames(x = gs_map(gs_integers(), identity)), "empty `x` column")
  bad(
    gs_data_frames(x = gs_vectors(gs_integers(), max_size = 3)),
    "Leave out the size"
  )
  bad(
    sample_of(gs_data_frames(x = gs_just(1:2), min_rows = 1)),
    "one value for each row.*gs_lists"
  )
  bad(
    gs_data_frames(x = gs_lists(gs_integers(), max_size = 3)),
    "Leave out the size"
  )
})

test_that("gs_lists() makes a list column", {
  tags <- gs_vectors(gs_sampled_from(c("a", "b")), max_size = 3)
  frames <- sample_of(gs_data_frames(
    id = gs_integers(1, 9),
    tags = gs_lists(tags),
    max_rows = 4
  ))
  expect_true(all(vapply(frames, function(x) is.list(x$tags), NA)))
  expect_true(all(vapply(
    frames,
    function(x) {
      length(x$tags) == nrow(x) && all(vapply(x$tags, is.character, NA))
    },
    NA
  )))
  expect_true(0 %in% vapply(frames, nrow, 1L))
  sizes <- unlist(lapply(frames, function(x) lengths(x$tags)))
  expect_setequal(sizes, 0:3)
})

test_that("a list column can be unique, and can hold NULL", {
  frames <- sample_of(gs_data_frames(
    x = gs_lists(gs_integers(0, 3), unique = TRUE),
    max_rows = 4
  ))
  expect_false(any(vapply(frames, function(x) anyDuplicated(x$x) > 0, NA)))
  null <- sample_of(gs_data_frames(
    x = gs_lists(gs_just(NULL)),
    min_rows = 2,
    max_rows = 2
  ))
  expect_identical(null[[1]]$x, list(NULL, NULL))
})

test_that("a column can be unique by part of its values", {
  frames <- sample_of(gs_data_frames(
    n = gs_vectors(gs_integers(0, 99), unique_by = function(x) x %/% 10L),
    id = gs_vectors(gs_integers(0, 20), unique = TRUE),
    max_rows = 8
  ))
  repeats <- function(f) {
    any(vapply(frames, function(x) anyDuplicated(f(x)) > 0, NA))
  }
  expect_false(repeats(function(x) x$n %/% 10L))
  expect_false(repeats(function(x) x$id))
  expect_gt(max(vapply(frames, nrow, 1L)), 3)
})

test_that("integers", {
  x <- sample_of(gs_integers(-5, 5, allow_na = TRUE))
  expect_true(all(vapply(x, is.integer, NA)))
  expect_setequal(unlist(x), c(-5:5, NA))
  full <- unlist(sample_of(gs_integers()))
  expect_false(anyNA(full))
  expect_true(any(full > 1e6) && any(full < -1e6))
})

test_that("doubles keep NA, NaN and Inf apart", {
  many <- function(...) unlist(sample_of(gs_vectors(gs_doubles(...), 20, 20)))
  x <- many(allow_na = TRUE)
  expect_true(
    any(is.nan(x)) && any(is.na(x) & !is.nan(x)) && any(is.infinite(x))
  )
  expect_true(all(is.finite(many(allow_nan = FALSE, allow_infinity = FALSE))))
  expect_true(all(many(0, 1) >= 0 & many(0, 1) <= 1))
  open <- many(min_value_exclusive = 0, max_value_exclusive = 1)
  expect_true(all(open > 0 & open < 1))
  tiny <- abs(many(allow_subnormal = FALSE, allow_nan = FALSE))
  expect_true(all(tiny == 0 | tiny >= .Machine$double.xmin))
})

test_that("booleans", {
  expect_setequal(unlist(sample_of(gs_booleans())), c(TRUE, FALSE))
  expect_setequal(
    unlist(sample_of(gs_booleans(allow_na = TRUE))),
    c(TRUE, FALSE, NA)
  )
  expect_lt(mean(unlist(sample_of(gs_weighted_booleans(0.05), 500))), 0.25)
})

test_that("text is valid UTF-8 of the right size", {
  x <- unlist(sample_of(gs_text(max_size = 6)))
  expect_true(all(validUTF8(x)))
  expect_true(all(nchar(x, "chars") <= 6))
  expect_true(any(Encoding(x) == "UTF-8") && any(x == ""))
  codes <- function(...) {
    unlist(lapply(sample_of(gs_text(min_size = 1, ...)), utf8ToInt))
  }
  expect_true(all(codes(codec = "ascii") < 128))
  expect_setequal(codes("abc"), utf8ToInt("abc"))
  expect_true(all(codes(min_codepoint = 97, max_codepoint = 122) %in% 97:122))
  expect_true(all(codes(categories = "Nd", codec = "ascii") %in% 48:57))
  expect_equal(unique(nchar(unlist(sample_of(gs_characters())), "chars")), 1L)
})

test_that("patterns and common formats", {
  expect_match(
    unlist(sample_of(gs_from_regex("[A-Z]{2}[0-9]{3}"))),
    "^[A-Z]{2}[0-9]{3}$"
  )
  expect_match(unlist(sample_of(gs_emails(), 50)), "@")
  expect_match(unlist(sample_of(gs_urls(), 50)), "^https?://")
  expect_true(all(nchar(unlist(sample_of(gs_domains(20), 50))) <= 20))
  expect_match(
    unlist(sample_of(gs_ip_addresses(4), 50)),
    "^([0-9]{1,3}[.]){3}[0-9]{1,3}$"
  )
  expect_match(
    unlist(sample_of(gs_ip_addresses(6), 50)),
    "^([0-9a-f]{4}:){7}[0-9a-f]{4}$"
  )
  expect_match(
    unlist(sample_of(gs_uuids(4), 50)),
    "^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
  )
  b <- sample_of(gs_binary(max_size = 4))
  expect_true(all(vapply(b, is.raw, NA)) && all(lengths(b) <= 4))
})

test_that("string generators survive being saved", {
  gen <- unserialize(serialize(gs_text(min_size = 3, max_size = 3), NULL))
  expect_equal(nchar(unlist(sample_of(gen, 5))), rep(3, 5))
})

test_that("vectors", {
  x <- sample_of(gs_vectors(gs_integers(), max_size = 3))
  expect_setequal(lengths(x), 0:3)
  expect_true(all(vapply(x, is.integer, NA)))
  dates <- as.Date("2026-01-01") + 0:3
  x <- sample_of(gs_vectors(gs_sampled_from(dates), max_size = 3))
  expect_true(all(vapply(x, inherits, NA, "Date")) && 0L %in% lengths(x))
  x <- sample_of(gs_vectors(gs_integers(1, 5), max_size = 5, unique = TRUE))
  expect_false(any(vapply(x, anyDuplicated, 0L) > 0))
  expect_error(gs_vectors(gs_map(gs_integers(), as.character)), "ptype")
  chr <- sample_of(gs_vectors(
    gs_map(gs_integers(), as.character),
    ptype = character()
  ))
  expect_true(all(vapply(chr, is.character, NA)))
  expect_error(sample_of(gs_vectors(gs_just(1:2), 1)), "length one")
})

test_that("lists, tuples and samples", {
  expect_setequal(lengths(sample_of(gs_lists(gs_none(), max_size = 3))), 0:3)
  expect_named(
    sample_of(gs_tuples(a = gs_integers(), b = gs_text()), 1)[[1]],
    c("a", "b")
  )
  expect_true(all(vapply(
    sample_of(gs_permutations(1:5)),
    function(x) identical(sort(x), 1:5),
    NA
  )))
  subs <- sample_of(gs_subsequences(letters[1:5]))
  expect_true(all(vapply(
    subs,
    function(x) !is.unsorted(x) && !anyDuplicated(x),
    NA
  )))
  expect_setequal(lengths(sample_of(gs_samples(1:3, max_size = 5))), 0:5)
  expect_true(all(
    lengths(sample_of(gs_samples(1:3, replacement = FALSE))) <= 3
  ))
  expect_identical(sample_of(gs_permutations(integer()), 1), list(integer()))
})

test_that("combinators", {
  expect_setequal(
    unlist(sample_of(gs_sampled_from(letters[1:3]))),
    letters[1:3]
  )
  expect_setequal(
    unlist(sample_of(gs_one_of(gs_just("a"), gs_just("b")))),
    c("a", "b")
  )
  expect_true(any(vapply(sample_of(gs_optional(gs_integers())), is.null, NA)))
  expect_true(all(
    unlist(sample_of(gs_map(gs_integers(1, 9), function(x) x * 2L))) %% 2L == 0L
  ))
  expect_true(all(
    unlist(sample_of(gs_filter(gs_integers(), function(x) x %% 2L == 0L))) %%
      2L ==
      0L
  ))
  flat <- sample_of(gs_flat_map(gs_integers(0, 3), function(n) {
    gs_vectors(gs_booleans(), n, n)
  }))
  expect_setequal(lengths(flat), 0:3)
  built <- sample_of(
    gs_builds(paste, gs_just("a"), gs_just("b"), sep = gs_just("-")),
    1
  )
  expect_identical(built, list("a-b"))
})

test_that("structures shrink", {
  msg <- failure_message(function(tc) {
    x <- tc$draw(gs_lists(gs_vectors(gs_integers())))
    stopifnot(sum(lengths(x)) < 3)
  })
  value <- eval(parse(text = sub("^x <- (.*?)\nsum.*", "\\1", msg)))
  expect_equal(sum(lengths(value)), 3)
  expect_equal(sum(unlist(value)), 0)
  msg <- failure_message(function(tc) {
    p <- tc$draw(gs_permutations(1:4))
    stop("no")
  })
  expect_match(msg, "p <- 1:4", fixed = TRUE)
})

test_that("NA is only reported when it matters", {
  na_ints <- gs_vectors(gs_integers(allow_na = TRUE))
  expect_match(
    failure_message(function(tc) {
      x <- tc$draw(na_ints)
      stopifnot(length(x) < 2)
    }),
    "x <- c(0L, 0L)",
    fixed = TRUE
  )
  expect_match(
    failure_message(function(tc) {
      x <- tc$draw(na_ints)
      stopifnot(!anyNA(x))
    }),
    "x <- NA_integer_",
    fixed = TRUE
  )
})

test_that("arguments are checked", {
  bad <- function(expr) expect_error(expr, class = "hegel_invalid_argument")
  bad(gs_integers(2, 1))
  bad(gs_integers(0.5, 1))
  bad(gs_integers(-2^31, 0))
  bad(gs_integers(allow_na = NA))
  bad(gs_doubles(1, 0))
  bad(gs_doubles(1, min_value_exclusive = 1))
  bad(gs_doubles(0, allow_nan = TRUE))
  bad(gs_doubles(0, 1, allow_infinity = TRUE))
  bad(gs_vectors(gs_integers(), -1))
  bad(gs_vectors(gs_integers(), 3, 1))
  bad(gs_lists(gs_integers))
  bad(gs_sampled_from(list()))
  bad(gs_one_of(1))
  bad(gs_text("a", codec = "ascii"))
  bad(gs_text(codec = "ebcdic"))
  bad(gs_from_regex("["))
  bad(gs_uuids(9))
  bad(gs_subsequences(1:2, min_size = 3))
})

test_that("generators print", {
  expect_output(
    print(gs_vectors(gs_integers())),
    "vectors(integers)",
    fixed = TRUE
  )
})

test_that("generators can be extended", {
  registerS3method(
    "do_draw",
    "dice",
    function(generator, tc) {
      sum(tc$draw(gs_vectors(
        gs_integers(1, generator$sides),
        generator$n,
        generator$n
      )))
    },
    envir = asNamespace("hegel")
  )
  dice <- new_generator("dice", n = 2, sides = 6, ptype = integer())
  expect_setequal(unlist(sample_of(dice)), 2:12)
  expect_true(0L %in% lengths(sample_of(gs_vectors(dice))))
  # Only the finished value is shown.
  msg <- failure_message(
    function(tc) {
      roll <- tc$draw(dice)
      stop("END")
    },
    print_blob = FALSE
  )
  expect_equal(msg, "roll <- 2L\nEND")
  expect_error(
    sample_of(new_generator("nothing")),
    "no `do_draw()` method",
    fixed = TRUE
  )
})

test_that("chained filters are one filter", {
  even <- function(x) x %% 2L == 0L
  gen <- gs_integers() |> gs_filter(even) |> gs_filter(function(x) x > 0L)
  expect_length(gen$predicates, 2)
  x <- unlist(sample_of(gen))
  expect_true(length(x) > 0 && all(even(x) & x > 0L))
})

test_that("text in Latin-1", {
  special <- function(x) x[Encoding(x) != "unknown"]
  x <- unlist(sample_of(gs_text(encodings = "latin1", min_size = 1)))
  expect_equal(unique(Encoding(special(x))), "latin1")
  codes <- unlist(lapply(enc2utf8(x), utf8ToInt))
  expect_true(all(codes < 256 & !codes %in% 128:159) && any(codes > 159))
  expect_true(all(nchar(x) <= 200))

  both <- unlist(sample_of(gs_vectors(
    gs_text(encodings = c("UTF-8", "latin1")),
    5,
    5
  )))
  expect_setequal(Encoding(special(both)), c("UTF-8", "latin1"))
  expect_true(all(validUTF8(enc2utf8(both))))

  some <- special(unlist(sample_of(gs_text(
    "a\u00e9\u2603",
    encodings = "latin1"
  ))))
  expect_setequal(unlist(strsplit(enc2utf8(some), "")), c("a", "\u00e9"))
  expect_error(gs_text(encodings = "utf-16"), class = "hegel_invalid_argument")
})

test_that("Latin-1 finds code that ignores encodings, and is only reported when it matters", {
  # Reads the bytes as UTF-8, as Rust and C often do.
  careless <- function(x) {
    y <- rawToChar(charToRaw(x))
    Encoding(y) <- "UTF-8"
    y
  }
  text <- gs_text(encodings = c("UTF-8", "latin1"))
  msg <- failure_message(
    function(tc) {
      x <- tc$draw(text)
      if (!identical(charToRaw(careless(x)), charToRaw(enc2utf8(x)))) {
        stop("END")
      }
    },
    print_blob = FALSE
  )
  expect_match(msg, '^x <- iconv\\(".*", "UTF-8", "latin1"\\)\nEND$')
  msg <- failure_message(
    function(tc) {
      x <- tc$draw(text)
      if (nchar(x) > 1) stop("END")
    },
    print_blob = FALSE
  )
  expect_equal(msg, 'x <- "00"\nEND')
})

test_that("lists and tuples of simple values keep their types", {
  dates <- sample_of(gs_lists(gs_dates(), max_size = 3))
  expect_setequal(lengths(dates), 0:3)
  expect_true(all(vapply(
    unlist(dates, recursive = FALSE),
    inherits,
    NA,
    "Date"
  )))
  x <- sample_of(gs_lists(gs_integers(1, 4), unique = TRUE))
  expect_false(any(vapply(x, anyDuplicated, 1L) > 0))
  rec <- sample_of(
    gs_tuples(a = gs_factors("x"), b = gs_text(), c = gs_datetimes()),
    1
  )[[1]]
  expect_named(rec, c("a", "b", "c"))
  expect_equal(rec$a, factor("x"))
  expect_s3_class(rec$c, "POSIXct")
  expect_equal(sample_of(gs_tuples(), 1), list(list()))
})

test_that("times of day respect their limits and precision", {
  x <- do.call(c, sample_of(gs_times("9:00", "17:30", precision = "minutes")))
  seconds <- as.double(x, units = "secs")
  expect_true(all(seconds >= 9 * 3600 & seconds <= 17.5 * 3600))
  expect_true(all(seconds %% 60 == 0))
  expect_s3_class(gs_times()$ptype, c("hms", "difftime"), exact = TRUE)

  # Both limits can be reached, though 0.3 isn't exact as a number.
  x <- sample_of(gs_times("0:00:00.1", "0:00:00.3", precision = "milliseconds"))
  expect_equal(range(vapply(x, as.double, 0)), c(0.1, 0.3))
  expect_identical(gs_times(as.difftime(1.5, units = "hours"))$min, 5400)
  x <- sample_of(gs_vectors(gs_times(allow_na = TRUE), 5, 5))
  expect_true(anyNA(do.call(c, x)))

  for (bad in list("24:00", "9", "9:60", 9, c("9:00", "10:00"), NA)) {
    expect_error(gs_times(bad), "time of day")
  }
  expect_error(gs_times("10:00", "9:00"), class = "hegel_invalid_argument")
})

test_that("durations have the units you ask for", {
  days <- sample_of(gs_durations(0, 14, units = "days", precision = "hours"))
  expect_true(all(vapply(days, units, "") == "days"))
  n <- vapply(days, as.double, 0)
  expect_true(all(n >= 0 & n <= 14))
  expect_equal(n * 24, round(n * 24))
  expect_true(any(n != round(n)))

  limit <- as.difftime(2, units = "hours")
  minutes <- sample_of(gs_durations(-limit, limit, units = "mins"))
  expect_lte(max(abs(vapply(minutes, as.double, 0))), 120)
  expect_true(any(vapply(sample_of(gs_durations()), as.double, 0) < 0))

  expect_error(gs_durations(units = "years"), "`units` must be one of")
  expect_error(gs_durations(2, 1), class = "hegel_invalid_argument")
  expect_error(gs_durations(1e12, units = "weeks"), "999999999 days")
})

test_that("times and durations are shown as code", {
  expect_identical(
    format_value(as.difftime(c(1.5, NA), units = "days")),
    "as.difftime(c(1.5, NA), units = \"days\")"
  )
  skip_if_not_installed("hms")
  values <- c(
    sample_of(gs_times()),
    sample_of(gs_vectors(gs_times(precision = "milliseconds", allow_na = TRUE)))
  )
  codes <- vapply(values, format_value, "")
  expect_true(all(startsWith(codes, "hms::")))
  expect_identical(
    format_value(hms::hms(c(34200, NA))),
    "hms::as_hms(c(\"09:30:00\", NA))"
  )
  expect_equal(lapply(codes, function(x) eval(parse(text = x))), values)
  expect_identical(format_value(gs_times()$ptype), "hms::as_hms(character(0))")
})

test_that("elements can be unique by part of them", {
  user <- gs_tuples(id = gs_integers(1, 5), name = gs_sampled_from(c("a", "b")))
  users <- sample_of(gs_lists(user, unique_by = function(x) x$id))
  ids <- lapply(users, function(u) vapply(u, function(x) x$id, 1L))
  expect_false(any(vapply(ids, anyDuplicated, 1L) > 0))
  names <- lapply(users, function(u) vapply(u, function(x) x$name, ""))
  expect_true(any(vapply(names, anyDuplicated, 1L) > 0))

  by_month <- gs_vectors(gs_dates(), unique_by = function(x) format(x, "%m"))
  x <- sample_of(by_month)
  expect_true(all(vapply(x, inherits, NA, "Date")))
  expect_false(any(
    vapply(x, function(d) anyDuplicated(format(d, "%m")), 1L) > 0
  ))

  # A minimum size is still reached
  x <- sample_of(gs_lists(gs_integers(0, 9), 5, 5, unique_by = function(x) {
    x %% 5L
  }))
  expect_true(all(lengths(x) == 5))

  expect_error(gs_lists(user, unique = TRUE, unique_by = identity), "not both")
  expect_error(gs_vectors(gs_integers(), unique_by = 1), "must be a function")
})

test_that("elements can have attributes", {
  zones <- structure(c("UTC", "Asia/Tokyo"), Version = "2025b")
  x <- unlist(hegel_examples(gs_sampled_from(zones), 20, seed = 1))
  expect_setequal(x, c("UTC", "Asia/Tokyo"))
  expect_error(gs_sampled_from(matrix(1:4, 2)), "vector or list")
  expect_error(gs_sampled_from(NULL), "vector or list")
})

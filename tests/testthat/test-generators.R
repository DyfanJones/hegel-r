draws <- function(gen, n = 300) gen_sample(gen, n, seed = 1)

test_that("integers respect bounds, length and NA", {
  x <- draws(gen_integer(-5, 5, len = c(0, 4), na = TRUE))
  expect_true(all(vapply(x, is.integer, NA)))
  expect_setequal(lengths(x), 0:4)
  expect_setequal(unlist(x), c(-5:5, NA))
  expect_false(anyNA(unlist(draws(gen_integer(len = 5)))))
  full <- unlist(draws(gen_integer()))
  expect_true(any(full > 1e6) && any(full < -1e6))
})

test_that("doubles keep NA, NaN and Inf apart", {
  x <- unlist(draws(gen_double(len = 20, na = TRUE, nan = TRUE, inf = TRUE)))
  expect_type(x, "double")
  expect_true(any(is.nan(x)) && any(is.na(x) & !is.nan(x)) && any(is.infinite(x)))
  expect_true(all(is.finite(unlist(draws(gen_double(len = 20))))))
  only_na <- unlist(draws(gen_double(len = 20, na = TRUE)))
  expect_true(anyNA(only_na) && !any(is.nan(only_na)))
  unit <- unlist(draws(gen_double(0, 1)))
  expect_true(all(unit >= 0 & unit <= 1))
})

test_that("logicals", {
  expect_setequal(unlist(draws(gen_logical())), c(TRUE, FALSE))
  expect_setequal(unlist(draws(gen_logical(na = TRUE))), c(TRUE, FALSE, NA))
})

test_that("strings are valid, sized UTF-8", {
  x <- unlist(draws(gen_character(chars = c(0, 6))))
  expect_true(all(validUTF8(x)))
  expect_true(all(nchar(x, "chars") <= 6))
  expect_true(any(Encoding(x) == "UTF-8") && any(x == ""))
  ascii <- unlist(draws(gen_character(alphabet = "ascii", na = TRUE)))
  expect_true(anyNA(ascii))
  expect_true(all(utf8ToInt(paste(ascii[!is.na(ascii)], collapse = "")) < 128))
})

test_that("string generators survive being saved", {
  gen <- gen_character(chars = 3)
  draws(gen, 2)
  gen <- unserialize(serialize(gen, NULL))
  expect_equal(nchar(unlist(draws(gen, 5))), rep(3, 5))
})

test_that("combinators", {
  expect_setequal(unlist(draws(gen_element(letters[1:3]))), letters[1:3])
  expect_setequal(unlist(draws(gen_one_of(gen_constant("a"), gen_logical()))), c("a", "TRUE", "FALSE"))
  expect_true(all(unlist(draws(gen_map(gen_integer(1, 9), function(x) x * 2L))) %% 2L == 0L))
  expect_identical(draws(gen_constant(NULL), 1), list(NULL))
  l <- draws(gen_list(gen_constant(NULL), len = c(0, 3)))
  expect_setequal(lengths(l), 0:3)
  rec <- draws(gen_list(a = gen_integer(), b = gen_character()), 3)[[1]]
  expect_named(rec, c("a", "b"))
  df <- draws(gen_compose(function(draw) {
    n <- draw(gen_integer(0, 4))
    data.frame(id = seq_len(n), v = draw(gen_double(len = n)))
  }), 50)
  expect_true(all(vapply(df, is.data.frame, NA)))
})

test_that("nested lists shrink", {
  msg <- failure_message(
    function(x) stopifnot(sum(lengths(x)) < 3),
    x = gen_list(gen_integer(len = c(0, 5)), len = c(0, 5))
  )
  expect_match(msg, "0L")
  value <- eval(parse(text = sub(".*  x = (.*)\nError:.*", "\\1", msg)))
  expect_equal(sum(lengths(value)), 3)
  expect_equal(sum(unlist(value)), 0)
})

test_that("arguments are checked", {
  expect_error(gen_integer(2, 1), "min <= max")
  expect_error(gen_integer(0.5, 1), "whole numbers")
  expect_error(gen_integer(-2^31, 0), "integer range")
  expect_error(gen_double(1, 0), "greater")
  expect_error(gen_integer(len = -1), "len")
  expect_error(gen_integer(len = c(3, 1)), "len")
  expect_error(gen_integer(na = NA), "na")
  expect_error(gen_element(list()), "empty")
  expect_error(gen_one_of(1), "generator")
  expect_error(gen_list(a = gen_logical(), len = 2), "single, unnamed")
})

test_that("generators print", {
  expect_output(print(gen_integer(len = c(0, 3), na = TRUE)), "integer[0..3] with NA", fixed = TRUE)
})

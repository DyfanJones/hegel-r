test_that("given() decorates a property", {
  skip_if_not_installed("adorn")
  `%@%` <- adorn::`%@%`
  good <- given(x = gen_integer(len = c(0, 9)), .seed = 1) %@% function(x) {
    expect_identical(rev(rev(x)), x)
  }
  expect_length(formals(good), 0)
  good()

  bad <- given(x = gen_integer(), .seed = 1) %@% function(x) stopifnot(x < 7)
  e <- tryCatch(bad(), hegel_falsified = identity)
  expect_match(conditionMessage(e), "x = 7L")
  expect_error(given(y = gen_integer()) %@% function(x) x, "no argument `y`")
})

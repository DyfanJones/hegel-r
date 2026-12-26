#' Random numbers
#'
#' R's own random numbers, such as those from `rnorm()` or `sample()`, are the same in
#' every test case. That way a failure can be repeated and shrunk, but on their own they
#' only test one set of numbers. There are two ways to vary them:
#'
#' * If the code you are testing uses random numbers, start the test with
#'   `set.seed(tc$draw(gs_seeds()))`. Each test case then gets different ones, and a
#'   failure still repeats exactly.
#' * If the test needs realistic numbers, draw them. `gs_normal()`, `gs_gamma()` and
#'   `gs_beta()` are like `rnorm()`, `rgamma()` and `rbeta()`, and can be shrunk.
#'
#' Hegel often uses a value again on purpose, as repeats find bugs. So to check a
#' statistic, such as the mean of a sample, use a seed and `rnorm()`.
#'
#' Unlike [gs_doubles()], these distributions rarely give extreme values, and never `NaN`
#' or infinity. So use `gs_doubles()` to look for bugs in general.
#'
#' Failures shrink towards `mean` for `gs_normal()`, and towards 0 for the others.
#'
#' @param mean,sd Mean and standard deviation.
#' @param shape,rate Shape and rate of the gamma distribution. The mean is
#'   `shape / rate`.
#' @param shape1,shape2 The two shapes of the beta distribution.
#' @return A generator. `gs_seeds()` makes whole numbers for `set.seed()`, and the others
#'   make doubles.
#' @name gs_random
#' @examples
#' # The code being tested uses random numbers
#' hegel_test(function(tc) {
#'   set.seed(tc$draw(gs_seeds()))
#'   x <- sample(10)
#'   stopifnot(identical(sort(x), 1:10))
#' })
#'
#' hegel_examples(gs_normal(mean = 100, sd = 15), 3)
#' hegel_examples(gs_vectors(gs_beta(2, 5), 3, 3), 2)
NULL

#' @rdname gs_random
#' @export
gs_seeds <- function() gs_integers(0, .Machine$integer.max)

#' @rdname gs_random
#' @export
gs_normal <- function(mean = 0, sd = 1) {
  check_finite(mean, "mean")
  check_positive(sd, "sd")
  distribution("normal", signed = TRUE, function(p, negative) {
    # The distance from the mean, so that 0 is the simplest.
    distance <- stats::qnorm(p / 2, lower.tail = FALSE) * sd
    if (negative) mean - distance else mean + distance
  })
}

#' @rdname gs_random
#' @export
gs_gamma <- function(shape, rate = 1) {
  check_positive(shape, "shape")
  check_positive(rate, "rate")
  distribution("gamma", signed = FALSE, function(p, negative) {
    # With a small shape, R can round this to 0, which isn't a possible value.
    max(stats::qgamma(p, shape, rate, lower.tail = FALSE), .Machine$double.xmin)
  })
}

#' @rdname gs_random
#' @export
gs_beta <- function(shape1, shape2) {
  check_positive(shape1, "shape1")
  check_positive(shape2, "shape2")
  distribution("beta", signed = FALSE, function(p, negative) {
    x <- stats::qbeta(p, shape1, shape2, lower.tail = FALSE)
    min(max(x, .Machine$double.xmin), 1 - .Machine$double.neg.eps)
  })
}

# `quantile` turns the chance of a larger value into the value.
distribution <- function(name, signed, quantile) {
  new_generator(
    "hegel_distribution",
    digit = gs_integers(0, 15),
    signed = signed,
    quantile = quantile,
    name = name,
    ptype = double()
  )
}

# Hegel favours the ends of a wide range, but picks evenly from one as small as this. So
# make an even number from digits, in base 16. Eight give as many values as runif().
digits <- 8
digit_values <- 16^-seq_len(digits)

#' @export
do_draw.hegel_distribution <- function(generator, tc) {
  x <- draw_elements(
    generator$digit,
    tc,
    c(digits, digits),
    label_of("distribution_digits")
  )
  negative <- generator$signed && draw_in_span(tc, gs_booleans())
  # 1 is the simplest, and 0 can't happen. For a normal value, 1 is the mean. For the
  # others it would be 0, so stay just inside.
  p <- 1 - sum(x * digit_values)
  if (!generator$signed) {
    p <- p - digit_values[[digits]] / 2
  }
  generator$quantile(p, negative)
}

check_finite <- function(x, arg) {
  if (!is.finite(check_number(x, arg))) {
    invalid_argument("`", arg, "` must be a finite number.")
  }
  x
}

check_positive <- function(x, arg) {
  if (check_finite(x, arg) <= 0) {
    invalid_argument("`", arg, "` must be above 0.")
  }
  x
}

#' Make your own kind of generator
#'
#' A generator is an S3 object: a list of fields that say what to draw, with a
#' class of its own on top of `hegel_generator`. The `do_draw()` method for that
#' class does the drawing.
#'
#' Most of the time you don't need this. [gs_composite()] turns a function into a
#' generator in one step. Write a class when you want something with named
#' options that you, or others, can look at and reuse.
#'
#' In a package, register the method with `@export` (roxygen2) or `S3method()` in
#' `NAMESPACE`. In a test file, use `registerS3method()`, as R doesn't look for
#' methods there.
#'
#' @param class Name of the class.
#' @param ... Named fields.
#' @param name Short name, used to print the generator and to help the shrinker
#'   tell generators apart.
#' @param ptype If it makes vectors, an empty vector of the same type. This lets
#'   [gs_vectors()] make empty vectors.
#' @param generator A generator.
#' @param tc A [test case][test_case]. Use `tc$draw()` to draw from other
#'   generators. Those draws aren't shown on their own, as they are part of the
#'   value you return.
#' @return `new_generator()` returns a generator. `do_draw()` returns a value.
#' @export
#' @examples
#' gs_dice <- function(n, sides = 6) {
#'   new_generator("dice", n = n, sides = sides, ptype = integer())
#' }
#' do_draw.dice <- function(generator, tc) {
#'   rolls <- gs_integers(1, generator$sides)
#'   sum(tc$draw(gs_vectors(rolls, generator$n, generator$n)))
#' }
#' registerS3method("do_draw", "dice", do_draw.dice)
#'
#' hegel_examples(gs_dice(2), 3)
new_generator <- function(class, ..., name = class, ptype = NULL) {
  out <- list(..., name = name, ptype = ptype)
  class(out) <- c(class, "hegel_generator")
  out
}

#' @rdname new_generator
#' @export
do_draw <- function(generator, tc) UseMethod("do_draw")

#' @export
do_draw.default <- function(generator, tc) {
  invalid_argument(
    "There is no `do_draw()` method for <",
    class(generator)[[1L]],
    ">."
  )
}

#' @export
print.hegel_generator <- function(x, ...) {
  cat("<hegel_generator> ", x$name, "\n", sep = "")
  invisible(x)
}

# Labels identify a generator to the shrinker. Each is a hash of its name, and is only
# worked out once.
labels <- new.env(parent = emptyenv())

label_of <- function(name) {
  label <- labels[[name]]
  if (is.null(label)) {
    label <- .Call(C_label, paste0("hegel.", name))
    assign(name, label, envir = labels)
  }
  label
}

# draw_kind_t in src/bridge.c.
KINDS <- c(
  integer = 0L,
  double = 1L,
  logical = 2L,
  character = 3L,
  date = 4L,
  timestamp = 5L,
  time = 6L,
  duration = 7L
)

# A generator of single values that C can also draw as whole vectors.
#   kind     one of KINDS
#   p        a number or two that the kind needs. See read_element() in src/bridge.c.
#   strings  for text. See string_generator().
#   attrs    attributes that turn what C makes into a factor, date and so on
element_generator <- function(
  name,
  kind,
  ptype,
  min = 0,
  max = 0,
  allow_na = FALSE,
  nan = FALSE,
  inf = FALSE,
  exclude_min = FALSE,
  exclude_max = FALSE,
  subnormal = TRUE,
  p = 0.5,
  strings = NULL,
  attrs = NULL
) {
  attributes(ptype) <- attrs
  new_generator(
    "hegel_element",
    name = name,
    ptype = ptype,
    kind = KINDS[[kind]],
    min = min,
    max = max,
    # In the order that read_element() has them.
    flags = c(
      check_flag(allow_na, "allow_na"),
      nan,
      inf,
      exclude_min,
      exclude_max,
      subnormal
    ),
    p = p,
    strings = strings,
    attrs = attrs
  )
}

# `label` is for a span around the draw. Leave it out if there is one already.
draw_elements <- function(g, tc, size, label = NULL) {
  out <- or_stop(.Call(
    C_draw_vector,
    tc$handle,
    g$kind,
    g$min,
    g$max,
    size,
    g$flags,
    g$p,
    string_handles(g),
    label
  ))
  if (!is.null(g$attrs)) {
    attributes(out) <- g$attrs
  }
  out
}

# A size: from one value to one value.
ONE <- c(1, 1)

#' @export
do_draw.hegel_element <- function(generator, tc) {
  draw_elements(generator, tc, ONE)
}

# What C needs to know to draw several of these together.
row_specs <- function(columns) {
  lapply(columns, function(g) {
    list(
      g$kind,
      g$min,
      g$max,
      g$flags,
      g$p,
      string_handles(g),
      label_of(g$name)
    )
  })
}

# Draw several columns together, as a list of equally long vectors. `unique` gives
# the columns that can't have repeated values.
draw_rows <- function(columns, tc, size, unique, specs = NULL) {
  if (is.null(specs)) {
    specs <- row_specs(columns)
  }
  out <- or_stop(.Call(
    C_draw_rows,
    tc$handle,
    specs,
    size,
    unique,
    label_of("data_frame_row")
  ))
  for (i in seq_along(columns)) {
    attrs <- .subset2(columns, i)$attrs
    if (!is.null(attrs)) attributes(out[[i]]) <- attrs
  }
  out
}

# To work the specs out only once, when a generator is made. NULL if there are strings, as
# they have pointers, which are lost if the generator is saved.
fixed_specs <- function(columns) {
  has_strings <- function(g) !is.null(g$strings)
  if (all_elements(columns) && !any(vapply(columns, has_strings, NA))) {
    row_specs(columns)
  }
}

all_elements <- function(gens) all(vapply(gens, inherits, NA, "hegel_element"))

NO_FLAGS <- c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)

# One whole number from `min` to `max`, which shrinks towards `min`.
draw_whole <- function(tc, min, max) {
  or_stop(.Call(
    C_draw_vector,
    tc$handle,
    KINDS[["integer"]],
    min,
    max,
    ONE,
    NO_FLAGS,
    0.5,
    NULL,
    NULL
  ))
}

draw_in_span <- function(tc, generator) {
  label <- label_of(generator$name)
  # For simple values, C does it all in one call.
  if (inherits(generator, "hegel_element")) {
    return(draw_elements(generator, tc, ONE, label))
  }
  or_stop(.Call(C_span_start, tc$handle, label))
  value <- do_draw(generator, tc)
  or_stop(.Call(C_span_stop, tc$handle, FALSE))
  value
}

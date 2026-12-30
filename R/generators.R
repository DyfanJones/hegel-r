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

# Labels identify a generator to the shrinker. They are hashes of its name, kept
# so that each is worked out once.
labels <- new.env(parent = emptyenv())

label_of <- function(name) {
  label <- labels[[name]]
  if (is.null(label)) {
    label <- .Call(C_label, paste0("hegel.", name))
    assign(name, label, envir = labels)
  }
  label
}

# A generator of single values that C can also draw as whole vectors.
#   flags  allow NA, NaN, infinity; exclude min, max; allow subnormal numbers
#   attrs  attributes that turn what C makes into a factor, date and so on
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
    kind = kind,
    min = min,
    max = max,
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

draw_elements <- function(g, tc, size, label = NULL) {
  strings <- if (!is.null(g$strings)) string_handles(g)
  out <- or_stop(.Call(
    C_draw_vector,
    tc$handle,
    g$kind,
    g$min,
    g$max,
    size,
    g$flags,
    g$p,
    strings,
    label
  ))
  if (!is.null(g$attrs)) {
    attributes(out) <- g$attrs
  }
  out
}

#' @export
do_draw.hegel_element <- function(generator, tc) {
  draw_elements(generator, tc, ONE)
}

ONE <- c(1, 1)

# What C needs to know to draw several of these together.
row_specs <- function(columns) {
  lapply(columns, function(g) {
    list(
      g$kind,
      g$min,
      g$max,
      g$flags,
      g$p,
      if (!is.null(g$strings)) string_handles(g),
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

# Worked out when a generator is made, unless it has strings. Those hold pointers,
# which don't survive the generator being saved.
fixed_specs <- function(columns) {
  if (!all_elements(columns)) {
    return(NULL)
  }
  if (!all(vapply(columns, function(g) is.null(g$strings), NA))) {
    return(NULL)
  }
  row_specs(columns)
}

all_elements <- function(gens) all(vapply(gens, inherits, NA, "hegel_element"))

NO_FLAGS <- c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)

# One whole number from `min` to `max`, which shrinks towards `min`.
draw_whole <- function(tc, min, max) {
  or_stop(.Call(
    C_draw_vector,
    tc$handle,
    0L,
    min,
    max,
    ONE,
    NO_FLAGS,
    0.5,
    NULL,
    NULL
  ))
}

#' Numbers and logical values
#'
#' Each generator makes a single value. Use [gs_vectors()] for longer vectors.
#'
#' `allow_na` is specific to R. When it is `TRUE`, some values are `NA`. Failures
#' only shrink to `NA` when an ordinary value wouldn't fail.
#'
#' @param min_value,max_value Smallest and largest value. `NULL` means no limit,
#'   apart from the range of the type.
#' @param allow_na If `TRUE`, `NA` can be generated.
#' @param allow_nan,allow_infinity Whether to generate `NaN` and infinite values.
#'   By default, `NaN` is allowed when there are no limits, and each infinity when
#'   there is no limit in its direction.
#' @param allow_subnormal Whether to generate numbers so close to zero that they
#'   lose precision.
#' @param min_value_exclusive,max_value_exclusive Limits that can't themselves be
#'   generated. Use these instead of `min_value` and `max_value`.
#' @param p Probability of `TRUE`.
#' @return A generator.
#' @name gs_numbers
#' @examples
#' hegel_examples(gs_integers(1, 6), 3)
#' hegel_examples(gs_doubles(0, 1), 3)
#' hegel_examples(gs_booleans(allow_na = TRUE), 3)
NULL

#' @rdname gs_numbers
#' @export
gs_integers <- function(min_value = NULL, max_value = NULL, allow_na = FALSE) {
  # -.Machine$integer.max - 1 is how R stores NA, so it isn't a valid integer.
  limit <- .Machine$integer.max
  min <- if (is.null(min_value)) {
    -limit
  } else {
    check_number(min_value, "min_value")
  }
  max <- if (is.null(max_value)) limit else check_number(max_value, "max_value")
  if (!is_whole(min) || !is_whole(max) || min < -limit || max > limit) {
    invalid_argument(
      "`min_value` and `max_value` must be whole numbers that fit in an R integer."
    )
  }
  if (min > max) {
    invalid_argument("`min_value` must not be greater than `max_value`.")
  }
  element_generator("integers", 0L, integer(), min, max, allow_na = allow_na)
}

#' @rdname gs_numbers
#' @export
gs_doubles <- function(
  min_value = NULL,
  max_value = NULL,
  allow_nan = NULL,
  allow_infinity = NULL,
  allow_subnormal = TRUE,
  min_value_exclusive = NULL,
  max_value_exclusive = NULL,
  allow_na = FALSE
) {
  bound <- function(value, exclusive, arg, default) {
    if (!is.null(value) && !is.null(exclusive)) {
      invalid_argument("Give `", arg, "` or `", arg, "_exclusive`, not both.")
    }
    if (!is.null(exclusive)) {
      return(check_number(exclusive, paste0(arg, "_exclusive")))
    }
    if (is.null(value)) default else check_number(value, arg)
  }
  min <- bound(min_value, min_value_exclusive, "min_value", -Inf)
  max <- bound(max_value, max_value_exclusive, "max_value", Inf)
  if (min > max) {
    invalid_argument("`min_value` must not be greater than `max_value`.")
  }
  if (is.null(allow_nan)) {
    allow_nan <- min == -Inf && max == Inf
  }
  if (is.null(allow_infinity)) {
    allow_infinity <- min == -Inf || max == Inf
  }
  check_flag(allow_nan, "allow_nan")
  check_flag(allow_infinity, "allow_infinity")
  if (allow_nan && (min > -Inf || max < Inf)) {
    invalid_argument("`allow_nan` can't be combined with a limit.")
  }
  if (allow_infinity && min > -Inf && max < Inf) {
    invalid_argument("`allow_infinity` can't be combined with both limits.")
  }
  element_generator(
    "doubles",
    1L,
    double(),
    min,
    max,
    allow_na = allow_na,
    nan = allow_nan,
    inf = allow_infinity,
    exclude_min = !is.null(min_value_exclusive),
    exclude_max = !is.null(max_value_exclusive),
    subnormal = check_flag(allow_subnormal, "allow_subnormal")
  )
}

#' @rdname gs_numbers
#' @export
gs_booleans <- function(allow_na = FALSE) {
  element_generator("booleans", 2L, logical(), allow_na = allow_na)
}

#' @rdname gs_numbers
#' @export
gs_weighted_booleans <- function(p, allow_na = FALSE) {
  p <- check_number(p, "p")
  if (p < 0 || p > 1) {
    invalid_argument("`p` must be between 0 and 1.")
  }
  element_generator(
    "weighted_booleans",
    2L,
    logical(),
    allow_na = allow_na,
    p = p
  )
}

# The engine's string generators are pointers, which don't survive saving a
# generator or storing one in a package. So a generator keeps the call that makes
# its pointer, and makes it again if it's gone.
new_strings <- function(...) {
  out <- new.env(parent = emptyenv())
  out$args <- list(...)
  out$pointer <- NULL
  # Report bad arguments now, not when a test runs.
  string_handle(out)
  out
}

string_handle <- function(strings) {
  if (!.Call(C_is_live, strings$pointer)) {
    args <- strings$args
    strings$pointer <- engine_call(switch(
      args[[1L]],
      text = do.call(.Call, c(list(C_text_generator), args[-1L])),
      regex = .Call(
        C_regex_generator,
        args[[2L]],
        args[[3L]],
        string_handle(args[[4L]])
      ),
      net = .Call(C_net_generator, args[[2L]], args[[3L]]),
      lark = .Call(
        C_grammar_new,
        args[[2L]],
        args[[3L]],
        args[[4L]],
        string_handle(args[[5L]])
      )
    ))
  }
  strings$pointer
}

# For UTF-8 and Latin-1. FALSE is for an encoding that isn't wanted.
string_handles <- function(g) {
  list(
    if (is.environment(g$strings)) string_handle(g$strings),
    if (!is.null(g$latin1)) string_handle(g$latin1)
  )
}

string_generator <- function(name, strings, allow_na = FALSE, latin1 = NULL) {
  out <- element_generator(
    name,
    3L,
    character(),
    allow_na = allow_na,
    strings = strings
  )
  out$latin1 <- latin1
  out
}

text_strings <- function(
  size,
  codec,
  min_codepoint,
  max_codepoint,
  categories,
  exclude_categories,
  include_characters,
  exclude_characters
) {
  if (!is.null(codec)) {
    check_string(codec, "codec")
  }
  # From codepoint 1: R strings can't contain NUL.
  codepoints <- c(
    max(
      1,
      if (is.null(min_codepoint)) {
        1
      } else {
        check_number(min_codepoint, "min_codepoint")
      }
    ),
    if (is.null(max_codepoint)) {
      4294967295
    } else {
      check_number(max_codepoint, "max_codepoint")
    }
  )
  new_strings(
    "text",
    size,
    codec,
    codepoints,
    categories,
    exclude_categories,
    paste(include_characters, collapse = ""),
    paste(exclude_characters, collapse = "")
  )
}

#' Strings and raw vectors
#'
#' `gs_text()` makes a string and `gs_characters()` makes a single character.
#' `gs_from_regex()` makes strings that match a pattern. `gs_binary()` makes a raw
#' vector. The others make strings in common formats.
#'
#' By default, text can contain any Unicode character, including emoji, combining
#' marks and control characters. The exception is the NUL character, which R
#' strings can't hold. Strings are marked as UTF-8, unless you ask for others with
#' `encodings`.
#'
#' @section Encodings:
#' R can hold text in several encodings, and marks each string with its own. Code
#' written in C, C++ or Rust often assumes that everything is UTF-8, and gives wrong
#' results for the rest. To check for that, use `encodings = c("UTF-8", "latin1")`.
#'
#' `identical()` treats `"\u00e9"` as the same string in either encoding, so your
#' code should give the same result too:
#'
#' ```
#' x <- tc$draw(gs_text(encodings = c("UTF-8", "latin1")))
#' expect_identical(my_function(x), my_function(enc2utf8(x)))
#' ```
#'
#' @param alphabet The characters to use: a string, or a vector of strings. Can't
#'   be combined with the other arguments that choose characters.
#' @param min_size,max_size Fewest and most characters (or bytes). `NULL` leaves
#'   the maximum to the engine.
#' @param codec Limit characters to `"ascii"`, `"latin-1"` or `"utf-8"`.
#' @param min_codepoint,max_codepoint Limit characters to a range of codepoints.
#' @param categories,exclude_categories Unicode categories to use or leave out,
#'   such as `"L"` for letters or `"Nd"` for digits.
#' @param include_characters,exclude_characters Characters to add or leave out.
#' @param encodings Encodings to mark strings with: `"UTF-8"`, `"latin1"` or both.
#'   Latin-1 only has 256 characters, so those strings use fewer of them.
#' @param allow_na If `TRUE`, `NA` can be generated.
#' @param regex A pattern in the syntax of Python's `re` module, which is close to
#'   `perl = TRUE`.
#' @param fullmatch If `TRUE`, the whole string matches the pattern. If `FALSE`,
#'   there can be other text around the match.
#' @param max_length Longest domain name.
#' @param v IP version, 4 or 6. `NULL` gives both.
#' @param version UUID version, from 1 to 5. `NULL` gives any.
#' @return A generator.
#' @name gs_strings
#' @examples
#' hegel_examples(gs_text(max_size = 8, codec = "ascii"), 3)
#' hegel_examples(gs_from_regex("[A-Z]{2}[0-9]{3}"), 3)
#' hegel_examples(gs_uuids(version = 4), 2)
NULL

#' @rdname gs_strings
#' @export
gs_text <- function(
  alphabet = NULL,
  min_size = 0,
  max_size = NULL,
  codec = NULL,
  min_codepoint = NULL,
  max_codepoint = NULL,
  categories = NULL,
  exclude_categories = NULL,
  include_characters = NULL,
  exclude_characters = NULL,
  encodings = "UTF-8",
  allow_na = FALSE
) {
  size <- check_sizes(min_size, max_size)
  if (
    !is.character(encodings) ||
      !length(encodings) ||
      !all(encodings %in% c("UTF-8", "latin1"))
  ) {
    invalid_argument("`encodings` must be \"UTF-8\", \"latin1\" or both.")
  }
  if (!is.null(alphabet)) {
    others <- list(
      codec,
      min_codepoint,
      max_codepoint,
      categories,
      exclude_categories,
      include_characters,
      exclude_characters
    )
    if (!all(vapply(others, is.null, NA))) {
      invalid_argument(
        "`alphabet` can't be combined with other arguments that choose characters."
      )
    }
    if (!is.character(alphabet) || anyNA(alphabet)) {
      invalid_argument("`alphabet` must be a string.")
    }
    # No categories at all, plus the characters asked for.
    categories <- character()
    include_characters <- alphabet
  }
  strings <- latin1 <- NULL
  if ("UTF-8" %in% encodings) {
    strings <- text_strings(
      size,
      codec,
      min_codepoint,
      max_codepoint,
      categories,
      exclude_categories,
      include_characters,
      exclude_characters
    )
  }
  if ("latin1" %in% encodings) {
    # U+0080 to U+009F aren't used: Windows reads those bytes as other characters.
    unused <- intToUtf8(128:159)
    latin1 <- text_strings(
      size,
      if (is.null(codec) || codec == "utf-8") "latin-1" else codec,
      min_codepoint,
      max_codepoint,
      categories,
      exclude_categories,
      only_latin1(include_characters),
      c(exclude_characters, unused)
    )
  }
  string_generator(
    "text",
    if (is.null(strings)) FALSE else strings,
    allow_na,
    latin1
  )
}

only_latin1 <- function(x) {
  code <- utf8ToInt(enc2utf8(paste(x, collapse = "")))
  intToUtf8(code[code < 256L])
}

#' @rdname gs_strings
#' @export
gs_characters <- function(
  codec = NULL,
  min_codepoint = NULL,
  max_codepoint = NULL,
  categories = NULL,
  exclude_categories = NULL,
  include_characters = NULL,
  exclude_characters = NULL
) {
  strings <- text_strings(
    c(1, 1),
    codec,
    min_codepoint,
    max_codepoint,
    categories,
    exclude_categories,
    include_characters,
    exclude_characters
  )
  string_generator("characters", strings)
}

#' @rdname gs_strings
#' @export
gs_from_regex <- function(regex, fullmatch = TRUE, alphabet = NULL) {
  check_string(regex, "regex")
  check_flag(fullmatch, "fullmatch")
  # Always given an alphabet, so that it can't include NUL.
  letters <- if (is.null(alphabet)) gs_text() else gs_text(alphabet)
  string_generator(
    "from_regex",
    new_strings("regex", regex, fullmatch, letters$strings)
  )
}

#' @rdname gs_strings
#' @export
gs_binary <- function(min_size = 0, max_size = NULL) {
  size <- check_sizes(min_size, max_size)
  new_generator("hegel_binary", size = size, name = "binary")
}

#' @export
do_draw.hegel_binary <- function(generator, tc) {
  or_stop(.Call(C_draw_bytes, tc$handle, generator$size))
}

#' @rdname gs_strings
#' @export
gs_emails <- function() string_generator("emails", new_strings("net", 0L, 0))

#' @rdname gs_strings
#' @export
gs_urls <- function() string_generator("urls", new_strings("net", 1L, 0))

#' @rdname gs_strings
#' @export
gs_domains <- function(max_length = 255) {
  max_length <- check_number(max_length, "max_length")
  string_generator("domains", new_strings("net", 2L, max_length))
}

#' @rdname gs_strings
#' @export
gs_ip_addresses <- function(v = NULL) {
  if (is.null(v)) {
    return(gs_one_of(gs_ip_addresses(4), gs_ip_addresses(6)))
  }
  if (!is_whole(v) || !v %in% c(4, 6)) {
    invalid_argument("`v` must be 4, 6 or NULL.")
  }
  new_generator(
    "hegel_ip_addresses",
    v = as.integer(v),
    name = "ip_addresses",
    ptype = character()
  )
}

#' @export
do_draw.hegel_ip_addresses <- function(generator, tc) {
  bytes <- or_stop(.Call(C_draw_fixed_bytes, tc$handle, generator$v, NULL))
  if (generator$v == 4L) {
    return(paste(as.integer(bytes), collapse = "."))
  }
  hex <- as.character(bytes)
  paste(paste0(hex[c(TRUE, FALSE)], hex[c(FALSE, TRUE)]), collapse = ":")
}

#' @rdname gs_strings
#' @export
gs_uuids <- function(version = NULL) {
  if (!is.null(version) && !(is_whole(version) && version %in% 1:5)) {
    invalid_argument("`version` must be from 1 to 5, or NULL.")
  }
  new_generator(
    "hegel_uuids",
    version = if (!is.null(version)) as.integer(version),
    name = "uuids",
    ptype = character()
  )
}

#' @export
do_draw.hegel_uuids <- function(generator, tc) {
  bytes <- or_stop(.Call(C_draw_fixed_bytes, tc$handle, 0L, generator$version))
  hex <- paste(as.character(bytes), collapse = "")
  paste(
    substring(hex, c(1, 9, 13, 17, 21), c(8, 12, 16, 20, 32)),
    collapse = "-"
  )
}

#' Vectors, lists and samples
#'
#' * `gs_vectors()` makes an atomic vector, by joining single values.
#' * `gs_lists()` makes a list, whose elements can be anything.
#' * `gs_tuples()` makes a list with one element from each generator. Name the
#'   generators to get a named list.
#' * `gs_permutations()` puts `elements` in a random order.
#' * `gs_subsequences()` picks some of `elements` and keeps them in order.
#' * `gs_samples()` picks from `elements` in any order.
#'
#' @param elements For `gs_vectors()` and `gs_lists()`, a generator for the
#'   elements. For the others, a vector or list to pick from.
#' @param min_size,max_size Shortest and longest length. `NULL` leaves the maximum
#'   to the engine.
#' @param unique If `TRUE`, all elements are different.
#' @param unique_by A function that gives the part of an element that must be
#'   different, such as `function(x) x$id`.
#' @param ptype An empty vector of the right type, such as `character()`. Only
#'   needed when `gs_vectors()` can't tell what an empty vector should be.
#' @param ... Generators.
#' @param replacement If `TRUE`, an element can be picked more than once.
#' @return A generator.
#' @name gs_collections
#' @examples
#' hegel_examples(gs_vectors(gs_integers(0, 9), max_size = 5), 3)
#' hegel_examples(gs_tuples(id = gs_integers(1, 9), ok = gs_booleans()), 2)
#' hegel_examples(gs_permutations(1:5), 2)
#'
#' # Users can share a name, but not an ID
#' user <- gs_tuples(id = gs_integers(1, 9), name = gs_sampled_from(c("a", "b")))
#' users <- gs_lists(user, max_size = 3, unique_by = \(x) x$id)
#' str(hegel_examples(users, 2))
NULL

#' @rdname gs_collections
#' @export
gs_vectors <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  ptype = NULL,
  unique_by = NULL
) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_unique(unique, unique_by)
  if (is.null(ptype)) {
    ptype <- elements$ptype
  }
  if (is.null(ptype) && min_size == 0) {
    invalid_argument(
      "Can't tell what an empty vector of these elements looks like. ",
      "Give `ptype`, such as `ptype = character()`, or set `min_size` to 1 or more."
    )
  }
  new_generator(
    "hegel_vectors",
    elements = elements,
    size = size,
    unique = unique,
    unique_by = unique_by,
    name = paste0("vectors(", elements$name, ")"),
    ptype = ptype
  )
}

#' @export
do_draw.hegel_vectors <- function(generator, tc) {
  elements <- generator$elements
  if (inherits(elements, "hegel_element") && is.null(generator$unique_by)) {
    if (generator$unique) {
      return(draw_rows(list(elements), tc, generator$size, 1L)[[1L]])
    }
    return(draw_elements(elements, tc, generator$size))
  }
  values <- draw_collection(generator, tc)
  if (length(values) == 0L) {
    return(generator$ptype)
  }
  if (!all(lengths(values) == 1L)) {
    invalid_argument(
      "`gs_vectors()` needs elements of length one. Use `gs_lists()` for others."
    )
  }
  do.call(c, values)
}

#' @rdname gs_collections
#' @export
gs_lists <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  unique = FALSE,
  unique_by = NULL
) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_unique(unique, unique_by)
  new_generator(
    "hegel_lists",
    elements = elements,
    size = size,
    unique = unique,
    unique_by = unique_by,
    name = paste0("lists(", elements$name, ")")
  )
}

#' @export
do_draw.hegel_lists <- function(generator, tc) {
  elements <- generator$elements
  if (inherits(elements, "hegel_element") && is.null(generator$unique_by)) {
    # Draw a vector in C, then split it up.
    x <- if (generator$unique) {
      draw_rows(list(elements), tc, generator$size, 1L)[[1L]]
    } else {
      draw_elements(elements, tc, generator$size)
    }
    if (is.null(elements$attrs)) {
      return(as.list(x))
    }
    return(lapply(seq_along(x), function(i) x[[i]]))
  }
  draw_collection(generator, tc)
}

check_unique <- function(unique, unique_by) {
  check_flag(unique, "unique")
  if (is.null(unique_by)) {
    return()
  }
  if (!is.function(unique_by)) {
    invalid_argument("`unique_by` must be a function.")
  }
  if (unique) {
    invalid_argument("Give `unique` or `unique_by`, not both.")
  }
}

draw_collection <- function(generator, tc) {
  coll <- or_stop(.Call(C_collection_new, tc$handle, generator$size))
  on.exit(.Call(C_collection_free, coll))
  unique_by <- if (generator$unique) identity else generator$unique_by
  out <- keys <- list()
  while (or_stop(.Call(C_collection_more, tc$handle, coll))) {
    value <- draw_in_span(tc, generator$elements)
    if (!is.null(unique_by)) {
      key <- unique_by(value)
      if (any(vapply(keys, identical, NA, key))) {
        or_stop(.Call(C_collection_reject, tc$handle, coll))
        next
      }
      keys[length(keys) + 1L] <- list(key)
    }
    # list() keeps the slot when the value is NULL.
    out[length(out) + 1L] <- list(value)
  }
  out
}

#' @rdname gs_collections
#' @export
gs_tuples <- function(...) {
  gens <- list(...)
  for (g in gens) {
    check_generator(g, "...")
  }
  new_generator(
    "hegel_tuples",
    elements = gens,
    fast = length(gens) > 0L && all_elements(gens),
    specs = fixed_specs(gens),
    name = "tuples"
  )
}

#' @export
do_draw.hegel_tuples <- function(generator, tc) {
  elements <- generator$elements
  if (!generator$fast) {
    return(lapply(elements, function(g) draw_in_span(tc, g)))
  }
  out <- draw_rows(elements, tc, ONE, integer(), generator$specs)
  names(out) <- names(elements)
  out
}

check_elements <- function(x, allow_empty = TRUE) {
  # is.vector() is FALSE if there are attributes, as with OlsonNames().
  plain <- (is.atomic(x) || is.list(x)) && !is.null(x) && is.null(dim(x))
  if (
    !is.vector(x) &&
      !(plain && !is.object(x)) &&
      !is.factor(x) &&
      !inherits(x, c("Date", "POSIXct", "difftime"))
  ) {
    invalid_argument("`elements` must be a vector or list.")
  }
  if (!allow_empty && length(x) == 0L) {
    invalid_argument("`elements` must not be empty.")
  }
  x
}

#' @rdname gs_collections
#' @export
gs_permutations <- function(elements) {
  check_elements(elements)
  new_generator(
    "hegel_permutations",
    elements = elements,
    name = "permutations"
  )
}

#' @export
do_draw.hegel_permutations <- function(generator, tc) {
  n <- length(generator$elements)
  index <- seq_len(n)
  # Swapping with itself is the simplest choice, so this shrinks to the original
  # order.
  for (i in seq_len(max(n - 1L, 0L))) {
    j <- i + draw_whole(tc, 0, n - i)
    index[c(i, j)] <- index[c(j, i)]
  }
  generator$elements[index]
}

sample_generator <- function(
  name,
  elements,
  min_size,
  max_size,
  unique,
  sorted
) {
  n <- length(check_elements(elements))
  size <- check_sizes(min_size, max_size)
  if (unique || n == 0L) {
    if (size[[1L]] > n) {
      invalid_argument("`min_size` is larger than the number of elements.")
    }
    size[[2L]] <- min(size[[2L]], n)
  }
  if (n == 0L) {
    return(gs_just(elements))
  }
  index <- gs_vectors(
    gs_integers(1L, n),
    size[[1L]],
    size[[2L]],
    unique = unique
  )
  new_generator(
    "hegel_samples",
    elements = elements,
    index = index,
    sorted = sorted,
    name = name
  )
}

#' @export
do_draw.hegel_samples <- function(generator, tc) {
  i <- do_draw(generator$index, tc)
  generator$elements[if (generator$sorted) sort(i) else i]
}

#' @rdname gs_collections
#' @export
gs_subsequences <- function(elements, min_size = 0, max_size = NULL) {
  sample_generator(
    "subsequences",
    elements,
    min_size,
    max_size,
    unique = TRUE,
    sorted = TRUE
  )
}

#' @rdname gs_collections
#' @export
gs_samples <- function(
  elements,
  min_size = 0,
  max_size = NULL,
  replacement = TRUE
) {
  check_flag(replacement, "replacement")
  sample_generator(
    "samples",
    elements,
    min_size,
    max_size,
    unique = !replacement,
    sorted = FALSE
  )
}

#' Factors, dates and times
#'
#' Each generator makes a single value. Use [gs_vectors()] for longer vectors, or
#' [gs_data_frames()] for columns.
#'
#' Dates and times include ones that often cause bugs, such as leap days, the ends
#' of years, and moments when clocks change. Failures shrink towards the first
#' level, or towards the start of the year 2000.
#'
#' `gs_times()` makes times of day, of the class that the hms package uses.
#' `gs_durations()` makes a `difftime`, which can be negative. Code that ignores the
#' units of a `difftime` is a common bug, so try more than one:
#' `gs_one_of(gs_durations(units = "secs"), gs_durations(units = "days"))`.
#'
#' `gs_datetimes()` is much slower over a long period, as the engine looks for
#' clock changes in every time zone. If a test is slow, set limits of a few years.
#'
#' @param levels Levels of the factor.
#' @param ordered If `TRUE`, make ordered factors.
#' @param min_value,max_value Earliest and latest value: a date or date-time, or a
#'   string that can be converted to one. Strings for `gs_datetimes()` are read in
#'   `tz`. By default, from the year 1 to 9999. For `gs_times()`, a string such as
#'   `"09:30"`, or a `difftime` since midnight. For `gs_durations()`, a `difftime`, or a
#'   number in `units`.
#' @param weekdays,months Limit dates to these weekdays (1 is Monday and 7 is
#'   Sunday) or months (1 to 12).
#' @param tz Time zone of the result.
#' @param units Units of the result: `"secs"`, `"mins"`, `"hours"`, `"days"` or
#'   `"weeks"`.
#' @param precision `"seconds"`, `"milliseconds"`, `"minutes"` or `"hours"`. R
#'   stores times as numbers that can't hold every fraction of a second exactly.
#' @param allow_na If `TRUE`, `NA` can be generated.
#' @return A generator.
#' @name gs_dates
#' @examples
#' hegel_examples(gs_factors(c("low", "high")), 2)
#' hegel_examples(gs_dates("2026-01-01", "2026-12-31", weekdays = 1:5), 3)
#' hegel_examples(gs_datetimes(tz = "Europe/London"), 3)
#' hegel_examples(gs_times("09:00", "17:30", precision = "minutes"), 3)
#' hegel_examples(gs_durations(0, 14, units = "days", precision = "hours"), 3)
NULL

#' @rdname gs_dates
#' @export
gs_factors <- function(levels, ordered = FALSE, allow_na = FALSE) {
  levels <- as.character(levels)
  if (length(levels) == 0L || anyNA(levels) || anyDuplicated(levels)) {
    invalid_argument("`levels` must be different values, with none missing.")
  }
  check_flag(ordered, "ordered")
  element_generator(
    "factors",
    0L,
    integer(),
    1,
    length(levels),
    allow_na = allow_na,
    attrs = list(levels = levels, class = c(if (ordered) "ordered", "factor"))
  )
}

# Turn a limit into a number, using `convert` for strings.
check_moment <- function(x, arg, default, class, convert) {
  if (is.null(x)) {
    return(default)
  }
  if (is.character(x)) {
    x <- tryCatch(convert(x), error = function(e) NULL)
  }
  if (!inherits(x, class) || length(x) != 1L || is.na(x)) {
    invalid_argument(
      "`",
      arg,
      "` must be a single ",
      if (class == "Date") "date" else "date-time",
      "."
    )
  }
  as.double(x)
}

check_order <- function(min, max) {
  if (min > max) {
    invalid_argument("`min_value` must not be later than `max_value`.")
  }
}

#' @rdname gs_dates
#' @export
gs_dates <- function(
  min_value = NULL,
  max_value = NULL,
  weekdays = NULL,
  months = NULL,
  allow_na = FALSE
) {
  # 0001-01-01 and 9999-12-31.
  min <- check_moment(min_value, "min_value", -719162, "Date", as.Date)
  max <- check_moment(max_value, "max_value", 2932896, "Date", as.Date)
  check_order(min, max)
  mask <- function(x, arg, n) {
    if (is.null(x)) {
      return(0)
    }
    if (!is.numeric(x) || length(x) == 0L || !all(x %in% seq_len(n))) {
      invalid_argument("`", arg, "` must be numbers from 1 to ", n, ".")
    }
    sum(2^(unique(x) - 1))
  }
  masks <- c(mask(weekdays, "weekdays", 7L), mask(months, "months", 12L))
  min <- ceiling(min)
  max <- floor(max)
  engine_call(.Call(C_validate_dates, min, max, masks))
  element_generator(
    "dates",
    4L,
    double(),
    min,
    max,
    allow_na = allow_na,
    p = masks,
    attrs = list(class = "Date")
  )
}

# hegel_precision_t in src/hegel.h.
PRECISIONS <- c(milliseconds = 2, seconds = 3, minutes = 4, hours = 5)

# In seconds.
UNITS <- c(secs = 1, mins = 60, hours = 3600, days = 86400, weeks = 604800)

check_choice <- function(x, arg, choices) {
  if (!check_string(x, arg) %in% names(choices)) {
    invalid_argument(
      "`",
      arg,
      "` must be one of ",
      paste0('"', names(choices), '"', collapse = ", "),
      "."
    )
  }
  choices[[x]]
}

#' @rdname gs_dates
#' @export
gs_datetimes <- function(
  min_value = NULL,
  max_value = NULL,
  tz = "UTC",
  precision = "seconds",
  allow_na = FALSE
) {
  check_string(tz, "tz")
  unit <- check_choice(precision, "precision", PRECISIONS)
  convert <- function(x) as.POSIXct(x, tz = tz)
  min <- check_moment(min_value, "min_value", -62135596800, "POSIXct", convert)
  max <- check_moment(max_value, "max_value", 253402300799, "POSIXct", convert)
  check_order(min, max)
  engine_call(.Call(C_validate_timestamps, min, max, unit))
  element_generator(
    "datetimes",
    5L,
    double(),
    min,
    max,
    allow_na = allow_na,
    p = unit,
    attrs = list(class = c("POSIXct", "POSIXt"), tzone = tz)
  )
}

#' @rdname gs_dates
#' @export
gs_times <- function(
  min_value = NULL,
  max_value = NULL,
  precision = "seconds",
  allow_na = FALSE
) {
  precision <- check_choice(precision, "precision", PRECISIONS)
  min <- check_time(min_value, "min_value", 0)
  max <- check_time(max_value, "max_value", LAST_TIME)
  check_order(min, max)
  engine_call(.Call(C_validate_times, min, max, precision))
  element_generator(
    "times",
    6L,
    double(),
    min,
    max,
    allow_na = allow_na,
    p = precision,
    attrs = list(units = "secs", class = c("hms", "difftime"))
  )
}

LAST_TIME <- 86399.999

# Seconds since midnight.
check_time <- function(x, arg, default) {
  if (is.null(x)) {
    return(default)
  }
  seconds <- NA
  if (is.character(x) && length(x) == 1L) {
    pattern <- "^([0-9]{1,2}):([0-9]{2})(:([0-9]{2}([.][0-9]+)?))?$"
    parts <- regmatches(x, regexec(pattern, x))[[1L]][c(2L, 3L, 5L)]
    parts[parts %in% ""] <- "0"
    parts <- as.numeric(parts)
    if (!anyNA(parts) && parts[[2L]] < 60 && parts[[3L]] < 60) {
      seconds <- sum(parts * c(3600, 60, 1))
    }
  } else if (inherits(x, "difftime") && length(x) == 1L) {
    seconds <- as.double(x, units = "secs")
  }
  if (is.na(seconds) || seconds < 0 || seconds > LAST_TIME) {
    invalid_argument(
      "`",
      arg,
      "` must be a single time of day, such as \"09:30\"."
    )
  }
  seconds
}

#' @rdname gs_dates
#' @export
gs_durations <- function(
  min_value = NULL,
  max_value = NULL,
  units = "secs",
  precision = "seconds",
  allow_na = FALSE
) {
  unit <- check_choice(units, "units", UNITS)
  precision <- check_choice(precision, "precision", PRECISIONS)
  # As in Hegel for Python, up to 999999999 days.
  most <- 999999999 * 86400
  seconds <- function(x, arg, default) {
    if (is.null(x)) {
      return(default)
    }
    if (inherits(x, "difftime")) {
      x <- as.double(x, units = "secs") / unit
    }
    x <- check_number(x, arg) * unit
    if (abs(x) > most) {
      invalid_argument("`", arg, "` must be within 999999999 days of zero.")
    }
    x
  }
  min <- seconds(min_value, "min_value", -most)
  max <- seconds(max_value, "max_value", most)
  if (min > max) {
    invalid_argument("`min_value` must not be longer than `max_value`.")
  }
  engine_call(.Call(C_validate_durations, min, max, precision))
  element_generator(
    "durations",
    7L,
    double(),
    min,
    max,
    allow_na = allow_na,
    p = c(precision, unit),
    attrs = list(class = "difftime", units = units)
  )
}

#' Data frames
#'
#' Give a generator for each column. Rows are generated one at a time, so failures
#' shrink to the few rows that matter. Unless you set `min_rows`, some data frames
#' have no rows, as these often cause bugs.
#'
#' @param ... Named generators, one for each column. Each makes one value, for one
#'   row. For a column without repeats, such as an ID, use
#'   `gs_vectors(..., unique = TRUE)`, or `unique_by`, and leave its size to the data
#'   frame. For a list column, use `gs_lists()` in the same way. It takes a generator
#'   for what goes in each row.
#' @param min_rows,max_rows Fewest and most rows. `NULL` leaves the maximum to the
#'   engine.
#' @return A generator of base data frames. For a tibble or data.table, convert it
#'   with [gs_map()].
#' @export
#' @examples
#' orders <- gs_data_frames(
#'   id = gs_vectors(gs_integers(1, 1000), unique = TRUE),
#'   group = gs_factors(c("a", "b")),
#'   date = gs_dates("2026-01-01", "2026-12-31"),
#'   value = gs_doubles(0, 100, allow_na = TRUE),
#'   max_rows = 5
#' )
#' hegel_examples(orders, 2)
#'
#' # Each row of `tags` has a character vector
#' tags <- gs_lists(gs_vectors(gs_sampled_from(c("new", "sale")), max_size = 2))
#' posts <- gs_data_frames(id = gs_integers(1, 9), tags = tags, max_rows = 3)
#' str(hegel_examples(posts, 2))
#'
#' # A bug: the total is NA if any value is missing
#' try(hegel_test(function(tc) {
#'   df <- tc$draw(orders)
#'   stopifnot(!is.na(sum(df$value)))
#' }))
gs_data_frames <- function(..., min_rows = 0, max_rows = NULL) {
  columns <- list(...)
  nms <- names(columns)
  if (
    length(columns) == 0L ||
      is.null(nms) ||
      !all(nzchar(nms)) ||
      anyDuplicated(nms)
  ) {
    invalid_argument(
      "Give each column a different name, as in `gs_data_frames(x = gs_integers())`."
    )
  }
  size <- check_sizes(min_rows, max_rows)
  # For each column that can't have repeats, a function that gives what to compare.
  unique_by <- vector("list", length(columns))
  ptypes <- columns
  is_list <- vapply(columns, inherits, NA, "hegel_lists")
  for (i in seq_along(columns)) {
    column <- check_generator(columns[[i]], nms[[i]])
    if (is_list[[i]]) {
      column$ptype <- list()
    }
    if (is.null(column$ptype) && size[[1L]] == 0) {
      invalid_argument(
        "Can't tell what an empty `",
        nms[[i]],
        "` column looks like. Use ",
        "`gs_vectors(..., ptype = )` for it, `gs_lists()` for a list column, or set ",
        "`min_rows` to 1 or more."
      )
    }
    ptypes[i] <- list(column$ptype)
    # A whole vector or list says what the column's values are like. Its length is ours.
    if (is_list[[i]] || inherits(column, "hegel_vectors")) {
      if (!identical(column$size, c(0, Inf))) {
        invalid_argument(
          "Leave out the size of the `",
          nms[[i]],
          "` column. It has one value for each row."
        )
      }
      unique_by[i] <- list(if (column$unique) identity else column$unique_by)
      columns[[i]] <- column$elements
    }
  }
  new_generator(
    "hegel_data_frames",
    columns = columns,
    ptypes = ptypes,
    size = size,
    unique = which(!vapply(unique_by, is.null, NA)),
    unique_by = unique_by,
    is_list = is_list,
    # C can compare whole values, but not call a function or make a list.
    fast = all_elements(columns) &&
      !any(is_list) &&
      all(vapply(
        unique_by,
        function(f) is.null(f) || identical(f, identity),
        NA
      )),
    specs = fixed_specs(columns),
    name = "data_frames"
  )
}

#' @export
do_draw.hegel_data_frames <- function(generator, tc) {
  columns <- generator$columns
  out <- if (generator$fast) {
    draw_rows(columns, tc, generator$size, generator$unique, generator$specs)
  } else {
    draw_mixed_rows(generator, tc)
  }
  n <- length(out[[1L]])
  names(out) <- names(columns)
  attr(out, "row.names") <- .set_row_names(n)
  class(out) <- "data.frame"
  out
}

# The same as draw_rows(), for when some columns can only be drawn from R.
draw_mixed_rows <- function(generator, tc) {
  columns <- generator$columns
  coll <- or_stop(.Call(C_collection_new, tc$handle, generator$size))
  on.exit(.Call(C_collection_free, coll))
  rows <- keys <- list()
  label <- label_of("data_frame_row")
  while (or_stop(.Call(C_collection_more, tc$handle, coll))) {
    or_stop(.Call(C_span_start, tc$handle, label))
    row <- lapply(columns, function(g) draw_in_span(tc, g))
    or_stop(.Call(C_span_stop, tc$handle, FALSE))
    wrong <- lengths(row) != 1L & !generator$is_list
    if (any(wrong)) {
      invalid_argument(
        "The `",
        names(columns)[wrong][[1L]],
        "` column must make one value for each row. For a list column, put its ",
        "generator in `gs_lists()`."
      )
    }
    key <- lapply(generator$unique, function(i) {
      generator$unique_by[[i]](row[[i]])
    })
    repeated <- any(vapply(
      keys,
      function(k) any(as.logical(Map(identical, k, key))),
      NA
    ))
    if (repeated) {
      or_stop(.Call(C_collection_reject, tc$handle, coll))
    } else {
      rows[[length(rows) + 1L]] <- row
      keys[[length(keys) + 1L]] <- key
    }
  }
  if (length(rows) == 0L) {
    return(generator$ptypes)
  }
  lapply(seq_along(columns), function(i) {
    values <- lapply(rows, .subset2, i)
    if (generator$is_list[[i]]) values else do.call(c, values)
  })
}

#' Choose and combine generators
#'
#' * `gs_just()` always gives `value`, and `gs_none()` always gives `NULL`.
#' * `gs_sampled_from()` picks one of `elements`.
#' * `gs_one_of()` picks one of several generators.
#' * `gs_optional()` gives `NULL` or a value.
#' * `gs_map()` changes each value with a function.
#' * `gs_filter()` keeps values for which `predicate` is `TRUE`. If that is rare,
#'   build valid values directly instead.
#' * `gs_flat_map()` uses each value to make another generator, and draws from it.
#' * `gs_composite()` builds a value with several draws. It is the most flexible:
#'   later draws can depend on earlier ones.
#' * `gs_builds()` calls a function with generated arguments.
#'
#' Failures shrink towards the first element or generator, and towards `NULL` for
#' `gs_optional()`.
#'
#' @param value Any R object.
#' @param elements A vector or list that isn't empty.
#' @param ... Generators.
#' @param generator A generator.
#' @param f A function of the generated value. For `gs_flat_map()` it returns a
#'   generator.
#' @param predicate A function that returns `TRUE` or `FALSE`.
#' @param fn A function that takes a [test case][test_case], draws from it, and
#'   returns a value.
#' @param target A function to call.
#' @return A generator.
#' @name gs_combinators
#' @examples
#' hegel_examples(gs_sampled_from(c("a", "b", "c")), 3)
#' hegel_examples(gs_integers(1, 9) |> gs_map(\(x) x * 10L), 3)
#'
#' # A range: the second draw depends on the first
#' ranges <- gs_composite(function(tc) {
#'   from <- tc$draw(gs_integers(0, 100))
#'   c(from = from, to = tc$draw(gs_integers(from, 100)))
#' })
#' hegel_examples(ranges, 2)
NULL

#' @rdname gs_combinators
#' @export
gs_just <- function(value) {
  new_generator(
    "hegel_just",
    value = value,
    name = "just",
    ptype = if (is.atomic(value)) value[0L]
  )
}

#' @export
do_draw.hegel_just <- function(generator, tc) generator$value

#' @rdname gs_combinators
#' @export
gs_none <- function() new_generator("hegel_just", value = NULL, name = "none")

#' @rdname gs_combinators
#' @export
gs_sampled_from <- function(elements) {
  check_elements(elements, allow_empty = FALSE)
  new_generator(
    "hegel_sampled_from",
    elements = elements,
    name = "sampled_from",
    ptype = if (is.atomic(elements)) elements[0L]
  )
}

#' @export
do_draw.hegel_sampled_from <- function(generator, tc) {
  generator$elements[[draw_whole(tc, 1, length(generator$elements))]]
}

new_one_of <- function(gens, name) {
  ptypes <- unique(lapply(gens, function(g) g$ptype))
  new_generator(
    "hegel_one_of",
    generators = gens,
    name = name,
    ptype = if (length(ptypes) == 1L) ptypes[[1L]]
  )
}

#' @rdname gs_combinators
#' @export
gs_one_of <- function(...) {
  gens <- list(...)
  if (length(gens) == 0L) {
    invalid_argument("Give at least one generator.")
  }
  for (g in gens) {
    check_generator(g, "...")
  }
  new_one_of(gens, "one_of")
}

#' @export
do_draw.hegel_one_of <- function(generator, tc) {
  gens <- generator$generators
  draw_in_span(tc, gens[[draw_whole(tc, 1, length(gens))]])
}

#' @rdname gs_combinators
#' @export
gs_optional <- function(generator) {
  new_one_of(
    list(gs_none(), check_generator(generator, "generator")),
    "optional"
  )
}

#' @rdname gs_combinators
#' @export
gs_map <- function(generator, f) {
  check_generator(generator, "generator")
  new_generator(
    "hegel_map",
    source = generator,
    f = match.fun(f),
    name = paste0("map(", generator$name, ")")
  )
}

#' @export
do_draw.hegel_map <- function(generator, tc) {
  generator$f(draw_in_span(tc, generator$source))
}

# HEGEL_FILTER_ATTEMPTS in src/hegel.h.
FILTER_ATTEMPTS <- 3L

#' @rdname gs_combinators
#' @export
gs_filter <- function(generator, predicate) {
  check_generator(generator, "generator")
  predicates <- list(match.fun(predicate))
  # A chain of filters is one filter, with one set of attempts.
  if (inherits(generator, "hegel_filter")) {
    predicates <- c(generator$predicates, predicates)
    generator <- generator$source
  }
  new_generator(
    "hegel_filter",
    source = generator,
    predicates = predicates,
    name = paste0("filter(", generator$name, ")"),
    ptype = generator$ptype
  )
}

#' @export
do_draw.hegel_filter <- function(generator, tc) {
  for (i in seq_len(FILTER_ATTEMPTS)) {
    or_stop(.Call(C_span_start, tc$handle, label_of("filter_attempt")))
    value <- draw_in_span(tc, generator$source)
    keep <- TRUE
    for (predicate in generator$predicates) {
      keep <- isTRUE(predicate(value))
      if (!keep) break
    }
    or_stop(.Call(C_span_stop, tc$handle, !keep))
    if (keep) return(value)
  }
  tc$reject()
}

#' @rdname gs_combinators
#' @export
gs_flat_map <- function(generator, f) {
  check_generator(generator, "generator")
  new_generator(
    "hegel_flat_map",
    source = generator,
    f = match.fun(f),
    name = paste0("flat_map(", generator$name, ")")
  )
}

#' @export
do_draw.hegel_flat_map <- function(generator, tc) {
  draw_in_span(
    tc,
    check_generator(generator$f(draw_in_span(tc, generator$source)), "f()")
  )
}

#' @rdname gs_combinators
#' @export
gs_composite <- function(fn) {
  new_generator("hegel_composite", fn = match.fun(fn), name = "composite")
}

# Draws made in `fn` aren't shown: tc only shows its outermost draw.
#' @export
do_draw.hegel_composite <- function(generator, tc) generator$fn(tc)

#' @rdname gs_combinators
#' @export
gs_builds <- function(target, ...) {
  new_generator(
    "hegel_builds",
    target = match.fun(target),
    arguments = gs_tuples(...),
    name = "builds"
  )
}

#' @export
do_draw.hegel_builds <- function(generator, tc) {
  do.call(generator$target, do_draw(generator$arguments, tc))
}

#' See what a generator makes
#'
#' For trying generators out. Don't use it to get data for a test, as it can't be
#' shrunk.
#'
#' @param generator A generator.
#' @param n Number of values.
#' @param seed A whole number for the same values each time.
#' @return A list of up to `n` values. There can be fewer if the generator has few
#'   possible values, or rejects many.
#' @export
#' @examples
#' hegel_examples(gs_integers(1, 100), 5)
hegel_examples <- function(generator, n = 10, seed = NULL) {
  check_generator(generator, "generator")
  settings <- hegel_settings(
    test_cases = n,
    seed = seed,
    phases = "generate",
    suppress_health_check = "all",
    verbosity = "quiet",
    show_statistics = FALSE
  )
  run <- .Call(C_run_start, resolve_settings(settings), NULL)
  on.exit(.Call(C_run_free, run))
  tc <- new_test_case()
  out <- list()
  while (.Call(C_next_case, run, tc)) {
    status <- tryCatch(
      {
        out[length(out) + 1L] <- list(draw_in_span(tc, generator))
        STATUS_VALID
      },
      hegel_stop_test = function(e) STATUS_OVERRUN,
      hegel_assume_failed = function(e) STATUS_INVALID
    )
    .Call(C_case_done, tc$handle, status, NULL)
  }
  out
}

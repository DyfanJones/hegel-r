# A generator has:
#   do_draw(tc)  makes a value
#   label()      identifies it to the shrinker (a hash, worked out on first use)
#   ptype        a zero-length example of the vectors it makes, if known
#   fast         how to draw a whole vector of these in C, if possible
new_generator <- function(name, do_draw, ptype = NULL, fast = NULL) {
  force(do_draw)
  hash <- NULL
  structure(
    list(
      name = name, do_draw = do_draw, ptype = ptype, fast = fast,
      label = function() {
        if (is.null(hash)) hash <<- .Call(C_label, paste0("hegel.", name))
        hash
      }
    ),
    class = "hegel_generator"
  )
}

#' @export
print.hegel_generator <- function(x, ...) {
  cat("<hegel_generator> ", x$name, "\n", sep = "")
  invisible(x)
}

# A generator of single values that C can also draw as whole vectors.
element_generator <- function(name, kind, ptype, min = 0, max = 0, allow_na = FALSE, nan = FALSE,
                              inf = FALSE, exclude_min = FALSE, exclude_max = FALSE,
                              subnormal = TRUE, p = 0.5, strings = function() NULL) {
  flags <- c(check_flag(allow_na, "allow_na"), nan, inf, exclude_min, exclude_max, subnormal)
  fast <- function(tc, size) {
    or_stop(.Call(C_draw_vector, tc$handle, kind, min, max, size, flags, p, strings()))
  }
  new_generator(name, function(tc) fast(tc, c(1, 1)), ptype = ptype, fast = fast)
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
  min <- if (is.null(min_value)) -limit else check_number(min_value, "min_value")
  max <- if (is.null(max_value)) limit else check_number(max_value, "max_value")
  if (!is_whole(min) || !is_whole(max) || min < -limit || max > limit) {
    invalid_argument("`min_value` and `max_value` must be whole numbers that fit in an R integer.")
  }
  if (min > max) invalid_argument("`min_value` must not be greater than `max_value`.")
  element_generator("integers", 0L, integer(), min, max, allow_na = allow_na)
}

#' @rdname gs_numbers
#' @export
gs_doubles <- function(min_value = NULL, max_value = NULL, allow_nan = NULL, allow_infinity = NULL,
                       allow_subnormal = TRUE, min_value_exclusive = NULL,
                       max_value_exclusive = NULL, allow_na = FALSE) {
  bound <- function(value, exclusive, arg, default) {
    if (!is.null(value) && !is.null(exclusive)) {
      invalid_argument("Give `", arg, "` or `", arg, "_exclusive`, not both.")
    }
    if (!is.null(exclusive)) return(check_number(exclusive, paste0(arg, "_exclusive")))
    if (is.null(value)) default else check_number(value, arg)
  }
  min <- bound(min_value, min_value_exclusive, "min_value", -Inf)
  max <- bound(max_value, max_value_exclusive, "max_value", Inf)
  if (min > max) invalid_argument("`min_value` must not be greater than `max_value`.")
  if (is.null(allow_nan)) allow_nan <- min == -Inf && max == Inf
  if (is.null(allow_infinity)) allow_infinity <- min == -Inf || max == Inf
  element_generator(
    "doubles", 1L, double(), min, max,
    allow_na = allow_na, nan = check_flag(allow_nan, "allow_nan"),
    inf = check_flag(allow_infinity, "allow_infinity"),
    exclude_min = !is.null(min_value_exclusive), exclude_max = !is.null(max_value_exclusive),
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
  if (p < 0 || p > 1) invalid_argument("`p` must be between 0 and 1.")
  element_generator("weighted_booleans", 2L, logical(), allow_na = allow_na, p = p)
}

# Build the engine's string generator on first use, and again if needed: pointers
# don't survive saving a generator, or storing one in a package.
string_handle <- function(build) {
  handle <- NULL
  function() {
    if (!.Call(C_is_live, handle)) handle <<- engine_call(build())
    handle
  }
}

string_generator <- function(name, build, allow_na = FALSE) {
  strings <- string_handle(build)
  # Report bad arguments now, not when a test runs.
  strings()
  out <- element_generator(name, 3L, character(), allow_na = allow_na, strings = strings)
  out$strings <- strings
  out
}

text_builder <- function(size, codec, min_codepoint, max_codepoint, categories, exclude_categories,
                         include_characters, exclude_characters) {
  if (!is.null(codec)) check_string(codec, "codec")
  # From codepoint 1: R strings can't contain NUL.
  codepoints <- c(
    max(1, if (is.null(min_codepoint)) 1 else check_number(min_codepoint, "min_codepoint")),
    if (is.null(max_codepoint)) 4294967295 else check_number(max_codepoint, "max_codepoint")
  )
  chars <- function(x) paste(x, collapse = "")
  function() {
    .Call(
      C_text_generator, size, codec, codepoints, categories, exclude_categories,
      chars(include_characters), chars(exclude_characters)
    )
  }
}

#' Strings and raw vectors
#'
#' `gs_text()` makes a string and `gs_characters()` makes a single character.
#' `gs_from_regex()` makes strings that match a pattern. `gs_binary()` makes a raw
#' vector. The others make strings in common formats.
#'
#' By default, text can contain any Unicode character, including emoji, combining
#' marks and control characters. The exception is the NUL character, which R
#' strings can't hold. Strings are marked as UTF-8.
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
gs_text <- function(alphabet = NULL, min_size = 0, max_size = NULL, codec = NULL,
                    min_codepoint = NULL, max_codepoint = NULL, categories = NULL,
                    exclude_categories = NULL, include_characters = NULL,
                    exclude_characters = NULL, allow_na = FALSE) {
  size <- check_sizes(min_size, max_size)
  if (!is.null(alphabet)) {
    others <- list(codec, min_codepoint, max_codepoint, categories, exclude_categories,
                   include_characters, exclude_characters)
    if (!all(vapply(others, is.null, NA))) {
      invalid_argument("`alphabet` can't be combined with other arguments that choose characters.")
    }
    if (!is.character(alphabet) || anyNA(alphabet)) invalid_argument("`alphabet` must be a string.")
    # No categories at all, plus the characters asked for.
    categories <- character()
    include_characters <- alphabet
  }
  build <- text_builder(size, codec, min_codepoint, max_codepoint, categories, exclude_categories,
                        include_characters, exclude_characters)
  string_generator("text", build, allow_na)
}

#' @rdname gs_strings
#' @export
gs_characters <- function(codec = NULL, min_codepoint = NULL, max_codepoint = NULL,
                          categories = NULL, exclude_categories = NULL,
                          include_characters = NULL, exclude_characters = NULL) {
  build <- text_builder(c(1, 1), codec, min_codepoint, max_codepoint, categories,
                        exclude_categories, include_characters, exclude_characters)
  string_generator("characters", build)
}

#' @rdname gs_strings
#' @export
gs_from_regex <- function(regex, fullmatch = TRUE, alphabet = NULL) {
  check_string(regex, "regex")
  check_flag(fullmatch, "fullmatch")
  # Always given an alphabet, so that it can't include NUL.
  letters <- if (is.null(alphabet)) gs_text() else gs_text(alphabet)
  string_generator("from_regex", function() .Call(C_regex_generator, regex, fullmatch, letters$strings()))
}

#' @rdname gs_strings
#' @export
gs_binary <- function(min_size = 0, max_size = NULL) {
  size <- check_sizes(min_size, max_size)
  new_generator("binary", function(tc) or_stop(.Call(C_draw_bytes, tc$handle, size)))
}

#' @rdname gs_strings
#' @export
gs_emails <- function() string_generator("emails", function() .Call(C_net_generator, 0L, 0))

#' @rdname gs_strings
#' @export
gs_urls <- function() string_generator("urls", function() .Call(C_net_generator, 1L, 0))

#' @rdname gs_strings
#' @export
gs_domains <- function(max_length = 255) {
  max_length <- check_number(max_length, "max_length")
  string_generator("domains", function() .Call(C_net_generator, 2L, max_length))
}

#' @rdname gs_strings
#' @export
gs_ip_addresses <- function(v = NULL) {
  if (is.null(v)) return(gs_one_of(gs_ip_addresses(4), gs_ip_addresses(6)))
  if (!is_whole(v) || !v %in% c(4, 6)) invalid_argument("`v` must be 4, 6 or NULL.")
  new_generator("ip_addresses", ptype = character(), do_draw = function(tc) {
    bytes <- or_stop(.Call(C_draw_fixed_bytes, tc$handle, as.integer(v), NULL))
    if (v == 4) return(paste(as.integer(bytes), collapse = "."))
    hex <- as.character(bytes)
    paste(paste0(hex[c(TRUE, FALSE)], hex[c(FALSE, TRUE)]), collapse = ":")
  })
}

#' @rdname gs_strings
#' @export
gs_uuids <- function(version = NULL) {
  if (!is.null(version) && !(is_whole(version) && version %in% 1:5)) {
    invalid_argument("`version` must be from 1 to 5, or NULL.")
  }
  version <- if (!is.null(version)) as.integer(version)
  new_generator("uuids", ptype = character(), do_draw = function(tc) {
    hex <- paste(as.character(or_stop(.Call(C_draw_fixed_bytes, tc$handle, 0L, version))), collapse = "")
    paste(substring(hex, c(1, 9, 13, 17, 21), c(8, 12, 16, 20, 32)), collapse = "-")
  })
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
NULL

#' @rdname gs_collections
#' @export
gs_vectors <- function(elements, min_size = 0, max_size = NULL, unique = FALSE, ptype = NULL) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_flag(unique, "unique")
  if (is.null(ptype)) ptype <- elements$ptype
  if (is.null(ptype) && min_size == 0) {
    invalid_argument(
      "Can't tell what an empty vector of these elements looks like. ",
      "Give `ptype`, such as `ptype = character()`, or set `min_size` to 1 or more."
    )
  }
  name <- sprintf("vectors(%s)", elements$name)
  if (!is.null(elements$fast) && !unique) {
    return(new_generator(name, function(tc) elements$fast(tc, size), ptype = ptype))
  }
  new_generator(name, ptype = ptype, do_draw = function(tc) {
    values <- draw_collection(tc, elements, size, unique)
    if (length(values) == 0L) return(ptype)
    if (!all(lengths(values) == 1L)) {
      invalid_argument("`gs_vectors()` needs elements of length one. Use `gs_lists()` for others.")
    }
    do.call(c, values)
  })
}

#' @rdname gs_collections
#' @export
gs_lists <- function(elements, min_size = 0, max_size = NULL, unique = FALSE) {
  check_generator(elements, "elements")
  size <- check_sizes(min_size, max_size)
  check_flag(unique, "unique")
  new_generator(sprintf("lists(%s)", elements$name), ptype = list(), do_draw = function(tc) {
    draw_collection(tc, elements, size, unique)
  })
}

draw_collection <- function(tc, elements, size, unique) {
  coll <- or_stop(.Call(C_collection_new, tc$handle, size))
  on.exit(.Call(C_collection_free, coll))
  out <- list()
  while (or_stop(.Call(C_collection_more, tc$handle, coll))) {
    value <- draw_in_span(tc, elements)
    if (unique && any(vapply(out, identical, NA, value))) {
      or_stop(.Call(C_collection_reject, tc$handle, coll))
    } else {
      # list() keeps the slot when the value is NULL.
      out[length(out) + 1L] <- list(value)
    }
  }
  out
}

#' @rdname gs_collections
#' @export
gs_tuples <- function(...) {
  gens <- list(...)
  for (g in gens) check_generator(g, "...")
  new_generator("tuples", function(tc) lapply(gens, function(g) draw_in_span(tc, g)))
}

check_elements <- function(x, allow_empty = TRUE) {
  if (!is.vector(x) && !is.factor(x) && !inherits(x, c("Date", "POSIXct", "difftime"))) {
    invalid_argument("`elements` must be a vector or list.")
  }
  if (!allow_empty && length(x) == 0L) invalid_argument("`elements` must not be empty.")
  x
}

#' @rdname gs_collections
#' @export
gs_permutations <- function(elements) {
  n <- length(check_elements(elements))
  new_generator("permutations", function(tc) {
    index <- seq_len(n)
    # Swapping with itself is the simplest choice, so this shrinks to the
    # original order.
    for (i in seq_len(max(n - 1L, 0L))) {
      j <- i + gs_integers(0L, n - i)$do_draw(tc)
      index[c(i, j)] <- index[c(j, i)]
    }
    elements[index]
  })
}

sample_generator <- function(name, elements, min_size, max_size, unique, sorted) {
  n <- length(check_elements(elements))
  size <- check_sizes(min_size, max_size)
  if (unique || n == 0L) {
    if (size[[1L]] > n) invalid_argument("`min_size` is larger than the number of elements.")
    size[[2L]] <- min(size[[2L]], n)
  }
  if (n == 0L) return(gs_just(elements))
  index <- gs_vectors(gs_integers(1L, n), size[[1L]], size[[2L]], unique = unique)
  new_generator(name, function(tc) {
    i <- index$do_draw(tc)
    elements[if (sorted) sort(i) else i]
  })
}

#' @rdname gs_collections
#' @export
gs_subsequences <- function(elements, min_size = 0, max_size = NULL) {
  sample_generator("subsequences", elements, min_size, max_size, unique = TRUE, sorted = TRUE)
}

#' @rdname gs_collections
#' @export
gs_samples <- function(elements, min_size = 0, max_size = NULL, replacement = TRUE) {
  check_flag(replacement, "replacement")
  sample_generator("samples", elements, min_size, max_size, unique = !replacement, sorted = FALSE)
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
#' # A data frame whose columns have the same length
#' data_frames <- gs_composite(function(tc) {
#'   n <- tc$draw(gs_integers(0, 5))
#'   data.frame(
#'     id = seq_len(n),
#'     value = tc$draw(gs_vectors(gs_doubles(0, 1), min_size = n, max_size = n))
#'   )
#' })
#' hegel_examples(data_frames, 2)
NULL

#' @rdname gs_combinators
#' @export
gs_just <- function(value) {
  force(value)
  new_generator("just", function(tc) value, ptype = if (is.atomic(value)) value[0L])
}

#' @rdname gs_combinators
#' @export
gs_none <- function() new_generator("none", function(tc) NULL)

#' @rdname gs_combinators
#' @export
gs_sampled_from <- function(elements) {
  check_elements(elements, allow_empty = FALSE)
  index <- gs_integers(1L, length(elements))
  new_generator(
    "sampled_from", function(tc) elements[[index$do_draw(tc)]],
    ptype = if (is.atomic(elements)) elements[0L]
  )
}

#' @rdname gs_combinators
#' @export
gs_one_of <- function(...) {
  gens <- list(...)
  if (length(gens) == 0L) invalid_argument("Give at least one generator.")
  for (g in gens) check_generator(g, "...")
  index <- gs_integers(1L, length(gens))
  ptypes <- unique(lapply(gens, function(g) g$ptype))
  new_generator(
    "one_of", function(tc) draw_in_span(tc, gens[[index$do_draw(tc)]]),
    ptype = if (length(ptypes) == 1L) ptypes[[1L]]
  )
}

#' @rdname gs_combinators
#' @export
gs_optional <- function(generator) {
  out <- gs_one_of(gs_none(), check_generator(generator, "generator"))
  new_generator("optional", out$do_draw)
}

#' @rdname gs_combinators
#' @export
gs_map <- function(generator, f) {
  check_generator(generator, "generator")
  f <- match.fun(f)
  new_generator(sprintf("map(%s)", generator$name), function(tc) f(draw_in_span(tc, generator)))
}

# HEGEL_FILTER_ATTEMPTS in src/hegel.h.
FILTER_ATTEMPTS <- 3L

#' @rdname gs_combinators
#' @export
gs_filter <- function(generator, predicate) {
  check_generator(generator, "generator")
  predicate <- match.fun(predicate)
  attempt <- gs_just(NULL)
  new_generator(
    sprintf("filter(%s)", generator$name), ptype = generator$ptype,
    do_draw = function(tc) {
      for (i in seq_len(FILTER_ATTEMPTS)) {
        or_stop(.Call(C_span_start, tc$handle, attempt$label()))
        value <- draw_in_span(tc, generator)
        keep <- isTRUE(predicate(value))
        or_stop(.Call(C_span_stop, tc$handle, !keep))
        if (keep) return(value)
      }
      tc$reject()
    }
  )
}

#' @rdname gs_combinators
#' @export
gs_flat_map <- function(generator, f) {
  check_generator(generator, "generator")
  f <- match.fun(f)
  new_generator(sprintf("flat_map(%s)", generator$name), function(tc) {
    draw_in_span(tc, check_generator(f(draw_in_span(tc, generator)), "f()"))
  })
}

#' @rdname gs_combinators
#' @export
gs_composite <- function(fn) {
  fn <- match.fun(fn)
  # Draws made in here aren't shown: tc only shows its outermost draw.
  new_generator("composite", function(tc) fn(tc))
}

#' @rdname gs_combinators
#' @export
gs_builds <- function(target, ...) {
  target <- match.fun(target)
  arguments <- gs_tuples(...)
  new_generator("builds", function(tc) do.call(target, arguments$do_draw(tc)))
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
    test_cases = n, seed = seed, phases = "generate", suppress_health_check = "all",
    verbosity = "quiet", show_statistics = FALSE
  )
  run <- .Call(C_run_start, resolve_settings(settings), NULL)
  on.exit(.Call(C_run_free, run))
  out <- list()
  while (!is.null(handle <- .Call(C_next_case, run))) {
    status <- tryCatch(
      {
        out[length(out) + 1L] <- list(new_test_case(handle)$draw(generator))
        STATUS_VALID
      },
      hegel_stop_test = function(e) STATUS_OVERRUN,
      hegel_assume_failed = function(e) STATUS_INVALID
    )
    .Call(C_case_done, handle, status, NULL)
  }
  out
}

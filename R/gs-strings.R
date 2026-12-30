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

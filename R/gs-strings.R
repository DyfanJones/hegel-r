# One of the engine's string generators, or a grammar. These are pointers, which are lost
# when a generator is saved, or stored in a package. So keep `make`, a function that gives
# the pointer, and call it again if need be.
new_strings <- function(make) {
  out <- new.env(parent = emptyenv())
  out$make <- make
  # Report bad arguments now, not when a test runs.
  string_handle(out)
  out
}

string_handle <- function(strings) {
  if (!.Call(C_is_live, strings$pointer)) {
    strings$pointer <- engine_call(strings$make())
  }
  strings$pointer
}

# Give either encoding, or both to choose between them for each string.
string_generator <- function(
  name,
  utf8 = NULL,
  latin1 = NULL,
  allow_na = FALSE
) {
  element_generator(
    name,
    "character",
    character(),
    allow_na = allow_na,
    strings = list(utf8, latin1)
  )
}

string_handles <- function(g) {
  if (!is.null(g$strings)) {
    lapply(g$strings, function(x) if (!is.null(x)) string_handle(x))
  }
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
  codepoints <- c(
    # R strings can't contain NUL.
    max(1, number_or(min_codepoint, "min_codepoint", 1)),
    number_or(max_codepoint, "max_codepoint", 4294967295)
  )
  include <- paste(include_characters, collapse = "")
  exclude <- paste(exclude_characters, collapse = "")
  new_strings(function() {
    .Call(
      C_text_generator,
      size,
      codec,
      codepoints,
      categories,
      exclude_categories,
      include,
      exclude
    )
  })
}

# The characters that a pattern can use. Never NULL, as the engine would then allow NUL.
alphabet_strings <- function(alphabet) {
  text <- if (is.null(alphabet)) gs_text() else gs_text(alphabet)
  text$strings[[1L]]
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
  if (!is_text(encodings) || !all(encodings %in% c("UTF-8", "latin1"))) {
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
  strings <- function(codec, include, exclude) {
    text_strings(
      size,
      codec,
      min_codepoint,
      max_codepoint,
      categories,
      exclude_categories,
      include,
      exclude
    )
  }
  string_generator(
    "text",
    utf8 = if ("UTF-8" %in% encodings) {
      strings(codec, include_characters, exclude_characters)
    },
    latin1 = if ("latin1" %in% encodings) {
      strings(
        if (is.null(codec) || codec == "utf-8") "latin-1" else codec,
        only_latin1(include_characters),
        # U+0080 to U+009F. Windows reads those bytes as other characters.
        c(exclude_characters, intToUtf8(128:159))
      )
    },
    allow_na = allow_na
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
  letters <- alphabet_strings(alphabet)
  strings <- new_strings(function() {
    .Call(C_regex_generator, regex, fullmatch, string_handle(letters))
  })
  string_generator("from_regex", strings)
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

# `kind` is for C_net_generator().
net_generator <- function(name, kind, max_length = 0) {
  strings <- new_strings(function() {
    .Call(C_net_generator, kind, max_length)
  })
  string_generator(name, strings)
}

#' @rdname gs_strings
#' @export
gs_emails <- function() net_generator("emails", 0L)

#' @rdname gs_strings
#' @export
gs_urls <- function() net_generator("urls", 1L)

#' @rdname gs_strings
#' @export
gs_domains <- function(max_length = 255) {
  max_length <- check_number(max_length, "max_length")
  net_generator("domains", 2L, max_length)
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

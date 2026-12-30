# Write a value as R code, so that it can be pasted back into R. Types that deparse()
# writes as their internals, such as structure(20454, class = "Date"), have code of our
# own. That is only used if it gives the same value.
format_value <- function(x) {
  x <- without_pointer(x)
  code <- tryCatch(
    {
      code <- if (is.object(x)) object_code(x) else bare_code(x)
      if (!is.null(code) && same_value(without_pointer(read_code(code)), x)) {
        code
      }
    },
    # Such as when the code needs a package that isn't installed.
    error = function(e) NULL
  )
  if (is.null(code)) plain_code(x) else code
}

plain_code <- function(x) {
  control <- c(
    "keepNA",
    "keepInteger",
    "niceNames",
    "showAttributes",
    "digits17"
  )
  paste(deparse(x, control = control), collapse = "\n  ")
}

# These give NULL to leave it to deparse().
bare_code <- function(x) {
  nms <- names(x)
  others <- setdiff(names(attributes(x)), "names")
  if (
    (is.character(x) || is.list(x)) &&
      length(x) &&
      !is.null(nms) &&
      all(nms %in% "")
  ) {
    # c() and list() can't give names that are all empty.
    sprintf(
      "structure(%s, names = %s)",
      format_value(unname(x)),
      plain_code(nms)
    )
  } else if (is.atomic(x) && identical(others, "dim") && length(dim(x)) == 2L) {
    sprintf(
      "matrix(%s, nrow = %d, ncol = %d)",
      format_value(as.vector(x)),
      nrow(x),
      ncol(x)
    )
  } else if (length(others)) {
    NULL
  } else if (is.character(x)) {
    text_code(x)
  } else if (is.double(x)) {
    number_code(x)
  } else if (is.list(x) && length(x)) {
    list_code(x)
  }
}

object_code <- function(x) {
  if (is.factor(x)) {
    return(factor_code(x))
  }
  switch(
    paste(class(x), collapse = "/"),
    "Date" = sprintf("as.Date(%s)", plain_code(iso_date(as.POSIXlt(x)))),
    "POSIXct/POSIXt" = datetime_code(x),
    "hms/difftime" = time_code(x),
    "difftime" = sprintf(
      "as.difftime(%s, units = %s)",
      plain_code(as.double(x)),
      plain_code(units(x))
    ),
    "data.frame" = data_frame_code(x),
    "tbl_df/tbl/data.frame" = if (length(x)) {
      columns_code("tibble::tibble", x)
    } else {
      sprintf("tibble::tibble(.rows = %d)", nrow(x))
    },
    "data.table/data.frame" = columns_code("data.table::data.table", x)
  )
}

factor_code <- function(x) {
  sprintf(
    "factor(%s, levels = %s%s)",
    plain_code(as.character(x)),
    plain_code(levels(x)),
    if (is.ordered(x)) ", ordered = TRUE" else ""
  )
}

datetime_code <- function(x) {
  tz <- attr(x, "tzone")
  if (!is.character(tz)) {
    return(NULL)
  }
  lt <- as.POSIXlt(x)
  time <- sprintf(
    "%s %02d:%02d:%02d",
    iso_date(lt),
    lt$hour,
    lt$min,
    as.integer(lt$sec)
  )
  time[is.na(x)] <- NA
  sprintf("as.POSIXct(%s, tz = %s)", plain_code(time), plain_code(tz))
}

iso_date <- function(lt) {
  out <- sprintf(
    "%04d-%02d-%02d",
    as.integer(lt$year + 1900),
    as.integer(lt$mon + 1L),
    as.integer(lt$mday)
  )
  out[is.na(lt)] <- NA
  out
}

time_code <- function(x) {
  s <- as.double(x)
  if (!all(is.na(s) | s == floor(s))) {
    # as_hms() loses a little when it reads part of a second.
    return(sprintf("hms::hms(%s)", plain_code(s)))
  }
  time <- sprintf(
    "%02.0f:%02.0f:%02.0f",
    s %/% 3600,
    s %/% 60 %% 60,
    s %% 60
  )
  time[is.na(s)] <- NA
  sprintf("hms::as_hms(%s)", plain_code(time))
}

data_frame_code <- function(x) {
  if (length(x) == 0L) {
    return(
      if (nrow(x) == 0L) {
        "data.frame()"
      } else {
        sprintf("data.frame(row.names = 1:%d)", nrow(x))
      }
    )
  }
  # data.frame() would split up a column that is a list, a matrix or a data frame.
  if (any(vapply(x, function(v) is.list(v) || length(dim(v)) > 0L, NA))) {
    return(sprintf(
      "structure(%s, class = \"data.frame\", row.names = %s)",
      list_code(as.list(x)),
      plain_code(attr(x, "row.names"))
    ))
  }
  columns_code("data.frame", x, check_names = TRUE)
}

# A call to `fn` with an argument for each column.
columns_code <- function(fn, x, check_names = FALSE) {
  names <- backtick(names(x))
  args <- c(
    paste(names, "=", vapply(x, format_value, "")),
    if (check_names && !identical(names, names(x))) "check.names = FALSE"
  )
  call_code(fn, args)
}

# With each argument on its own line.
call_code <- function(fn, args) {
  paste0(fn, "(\n", paste0(indent(args), collapse = ",\n"), "\n)")
}

indent <- function(text, by = "  ") {
  paste0(by, gsub("\n", paste0("\n", by), text, fixed = TRUE))
}

backtick <- function(names) {
  ifelse(make.names(names) == names, names, paste0("`", names, "`"))
}

# A data.table has a pointer to itself, which can't be written as code. It works without.
without_pointer <- function(x) {
  if (inherits(x, "data.table")) {
    attr(x, ".internal.selfref") <- NULL
  }
  x
}

same_value <- function(x, y) {
  is_close(x, y) &&
    identical(class(x), class(y)) &&
    (!is.character(x) || identical(Encoding(x), Encoding(y)))
}

# On ARM, R can make a rounding error when it reads a number with 17 digits, so allow for
# one in each number. all.equal() can't do this, as it uses the average difference, which
# can be Inf.
is_close <- function(x, y) {
  if (!(is.double(x) && is.double(y)) && !(is.list(x) && is.list(y))) {
    return(isTRUE(all.equal(x, y, check.environment = FALSE)))
  }
  # as.POSIXct() can differ in how it orders its attributes.
  kept <- names(attributes(x))
  if (
    length(x) != length(y) ||
      !setequal(kept, names(attributes(y))) ||
      !all(vapply(kept, function(a) is_close(attr(x, a), attr(y, a)), NA))
  ) {
    return(FALSE)
  }
  # A time is written as text, so it has no rounding error.
  tolerance <- if (inherits(x, "POSIXct")) 0 else 1e-14
  x <- unclass(x)
  y <- unclass(y)
  if (is.list(x)) {
    return(all(as.logical(Map(is_close, x, y))))
  }
  missing <- is.na(x)
  identical(as.vector(missing), as.vector(is.na(y))) &&
    all((x == y | abs(x - y) <= tolerance * pmin(abs(x), abs(y)))[!missing])
}

read_code <- function(code) {
  eval(parse(text = code, keep.source = FALSE), baseenv())
}

# Numbers that R may not read back from their digits:
# * The largest number. ARM reads it as Inf, and Windows writes its last digit wrong. Hegel
#   often tries it, so write its name.
# * Very small numbers. Write them in hexadecimal, which is exact. Windows can't read the
#   smallest that way, so write those as a multiple of the smallest number there is.
number_code <- function(x) {
  if (
    !.Machine$double.xmax %in% abs(x) && is_close(read_code(plain_code(x)), x)
  ) {
    return(NULL)
  }
  codes <- vapply(
    unname(x),
    function(number) {
      code <- plain_code(number)
      if (number %in% .Machine$double.xmax) {
        ".Machine$double.xmax"
      } else if (number %in% -.Machine$double.xmax) {
        "-.Machine$double.xmax"
      } else if (is_close(read_code(code), number)) {
        code
      } else if (abs(number) < .Machine$double.xmin) {
        sprintf("%.0f * 2^-1074", number * 2^1000 * 2^74)
      } else {
        sprintf("%a", number)
      }
    },
    ""
  )
  join_codes(x, codes)
}

# Code for each element of a vector, as one piece of code.
join_codes <- function(x, codes) {
  if (length(codes) == 1L && is.null(names(x))) {
    codes
  } else {
    sprintf("c(%s)", paste0(name_codes(x), codes, collapse = ", "))
  }
}

# Text that deparse() doesn't write well: Latin-1, which would paste back as UTF-8,
# characters that can't be seen, and anything beyond ASCII when R isn't running in UTF-8.
text_code <- function(x) {
  if (all(is.na(x) | !grepl("[^ -~]", enc2utf8(x), perl = TRUE))) {
    return(NULL)
  }
  codes <- vapply(enc2utf8(x), quote_text, "", USE.NAMES = FALSE)
  latin1 <- Encoding(x) == "latin1"
  codes[latin1] <- sprintf('iconv(%s, "UTF-8", "latin1")', codes[latin1])
  join_codes(x, codes)
}

# On one line if it fits.
list_code <- function(x) {
  codes <- paste0(name_codes(x), vapply(x, format_value, "", USE.NAMES = FALSE))
  one_line <- sprintf("list(%s)", paste(codes, collapse = ", "))
  if (nchar(one_line) <= 80L && !any(grepl("\n", codes, fixed = TRUE))) {
    one_line
  } else {
    call_code("list", codes)
  }
}

# `name = ` for each element, or nothing for one without a name.
name_codes <- function(x) {
  nms <- names(x)
  if (is.null(nms)) {
    return(rep("", length(x)))
  }
  simple <- make.names(nms) == nms & !grepl("[^ -~]", nms, perl = TRUE)
  ifelse(
    nms == "",
    "",
    paste0(ifelse(simple, nms, vapply(nms, quote_text, "")), " = ")
  )
}

quote_text <- function(s) {
  if (is.na(s)) {
    return("NA")
  }
  code <- utf8ToInt(s)
  chars <- strsplit(s, "", fixed = TRUE)[[1L]]
  known <- c(
    "\\" = "\\\\",
    "\"" = "\\\"",
    "\n" = "\\n",
    "\t" = "\\t",
    "\r" = "\\r"
  )
  escape <- code < 32L |
    code == 127L |
    (code > 127L &
      (!l10n_info()[["UTF-8"]] | grepl("^[\\p{Z}\\p{C}]", chars, perl = TRUE)))
  # R on Windows can't read a string with both an escape and one of these as itself.
  if (any(escape & !chars %in% names(known))) {
    escape <- escape | code > 65535L
  }
  out <- ifelse(
    escape,
    sprintf(ifelse(code > 65535L, "\\U%08x", "\\u%04x"), code),
    chars
  )
  simple <- chars %in% names(known)
  out[simple] <- known[chars[simple]]
  paste0("\"", paste(out, collapse = ""), "\"")
}

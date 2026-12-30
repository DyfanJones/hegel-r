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

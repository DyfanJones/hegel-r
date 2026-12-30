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

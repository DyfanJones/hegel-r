#' Test a sequence of actions
#'
#' For code that remembers things between calls, such as a connection, a cache or
#' a file. You describe the actions and what should always be true. Hegel makes up
#' sequences of actions, and if one breaks, shrinks it to the few that matter.
#'
#' For each test case, `start` makes a new state. Then Hegel picks an action, runs
#' it, and runs the checks in `always`, up to `steps` times. The checks also run
#' before the first action.
#'
#' A test usually compares the real thing with a simple version of it that you know
#' is right, such as a list. Keep both in the state.
#'
#' @section The state:
#' Actions change the state in place, as in `state$count <- state$count + 1`. There
#' is no need to return it.
#'
#' @section Actions that don't always apply:
#' Start the action with `tc$assume()`. If the condition is `FALSE`, Hegel skips the
#' action and picks another. Do this before changing anything.
#'
#' ```
#' remove = function(state, tc) {
#'   tc$assume(length(state$names) > 0)
#'   name <- tc$draw(gs_sampled_from(state$names))
#'   ...
#' }
#' ```
#'
#' @param start A function that returns a new state: a named list, or an
#'   environment. It can take a [test case][test_case], to draw values from.
#' @param actions A named list of functions. Each takes the state, and a
#'   [test case][test_case] if it needs to draw values.
#' @param always A function, or a named list of them, that checks what should be
#'   true after every action. Each takes the state.
#' @param finish A function that takes the state and cleans up, such as by closing a
#'   connection. It runs at the end of every test case, even one that fails.
#' @param steps The most actions in one test case.
#' @param weights How often to pick each action compared with the others, as in
#'   `c(add = 3)`. Actions you leave out have a weight of 1. This is a guide and not
#'   an exact share, as Hegel also turns some actions off for part of a test case. It
#'   makes little difference if there are only two or three actions.
#' @inheritParams hegel_test
#' @return `NULL`, invisibly. There is a warning if an action was skipped every time,
#'   as it wasn't tested.
#' @seealso [hegel_test()] for testing one input at a time.
#' @export
#' @examples
#' # A basket with a bug: emptying it doesn't reset the count
#' new_basket <- function() {
#'   items <- character()
#'   count <- 0
#'   list(
#'     add = function(x) {
#'       items <<- c(items, x)
#'       count <<- count + 1
#'     },
#'     empty = function() items <<- character(),
#'     size = function() count
#'   )
#' }
#'
#' try(hegel_stateful(
#'   start = function() list(basket = new_basket(), expected = 0),
#'   actions = list(
#'     add = function(state, tc) {
#'       item <- tc$draw(gs_text())
#'       state$basket$add(item)
#'       state$expected <- state$expected + 1
#'     },
#'     empty = function(state) {
#'       state$basket$empty()
#'       state$expected <- 0
#'     }
#'   ),
#'   always = function(state) {
#'     stopifnot(state$basket$size() == state$expected)
#'   }
#' ))
hegel_stateful <- function(
  start,
  actions,
  always = NULL,
  finish = NULL,
  ...,
  steps = 50,
  weights = NULL,
  settings = NULL,
  reproduce_failure = NULL
) {
  machine <- list(
    start = as_step(start, "start", needs_state = FALSE),
    actions = as_steps(actions, "actions"),
    always = if (is.function(always)) {
      list(as_step(always, "always"))
    } else if (!is.null(always)) {
      as_steps(always, "always")
    },
    finish = if (!is.null(finish)) as_step(finish, "finish"),
    steps = steps
  )
  if (!is_whole(steps) || steps < 1) {
    invalid_argument("`steps` must be a whole number that is at least 1.")
  }
  machine$names <- enc2utf8(names(machine$actions))
  machine$weights <- check_weights(weights, names(machine$actions))
  ran <- new.env(parent = emptyenv())
  ran$finished <- logical(length(machine$names))
  ran$skipped <- integer(length(machine$names))
  run_property(
    function(tc) run_machine(machine, tc, ran),
    update_settings(settings, ...),
    reproduce_failure,
    list(),
    "hegel_stateful"
  )
  warn_if_never_run(machine$names, ran)
  invisible()
}

# One weight for each action, in the same order.
check_weights <- function(weights, actions) {
  out <- rep(1, length(actions))
  if (is.null(weights)) {
    return(out)
  }
  if (
    !is.numeric(weights) ||
      is.null(names(weights)) ||
      anyDuplicated(names(weights)) ||
      !all(is.finite(weights) & weights > 0)
  ) {
    invalid_argument(
      "`weights` must be numbers above 0, each with the name of an action."
    )
  }
  unknown <- setdiff(names(weights), actions)
  if (length(unknown)) {
    invalid_argument("`weights` has no action called `", unknown[[1L]], "`.")
  }
  out[match(names(weights), actions)] <- weights
  out
}

as_steps <- function(x, arg) {
  if (
    !is.list(x) ||
      !length(x) ||
      is.null(names(x)) ||
      !all(nzchar(names(x))) ||
      anyDuplicated(names(x))
  ) {
    invalid_argument(
      "`",
      arg,
      "` must be a list of functions, each with its own name."
    )
  }
  Map(function(f, name) as_step(f, paste0(arg, "$", name)), x, names(x))
}

# One of the user's functions, and what is worked out about it once per run.
as_step <- function(f, arg, needs_state = TRUE) {
  if (!is.function(f)) {
    invalid_argument("`", arg, "` must be a function.")
  }
  params <- names(formals(args(f)))
  if (needs_state && !length(params)) {
    invalid_argument(
      "`",
      arg,
      "` must take the state as its first argument, as in `function(state)`."
    )
  }
  list(
    fn = f,
    arg = arg,
    draws = find_draws(f),
    takes_tc = length(params) > as.integer(needs_state) || "..." %in% params
  )
}

# In these, the user's function is called `test_fn`, which is how a failure finds the
# line it came from. See last_test_frame().
call_start <- function(test_fn, takes_tc, tc) {
  if (takes_tc) test_fn(tc) else test_fn()
}
call_step <- function(test_fn, takes_tc, state, tc) {
  if (takes_tc) test_fn(state, tc) else test_fn(state)
}

run_machine <- function(machine, tc, ran) {
  scope_draws(tc, machine$start$draws)
  state <- as_state(call_start(machine$start$fn, machine$start$takes_tc, tc))
  finish <- machine$finish
  if (!is.null(finish)) {
    # The failure to report is the one that got us here, not one from cleaning up.
    on.exit(
      if (!is.null(finish)) {
        tryCatch(
          call_step(finish$fn, finish$takes_tc, state, tc),
          error = function(e) NULL
        )
      }
    )
  }

  engine <- or_stop(.Call(
    C_machine_new,
    tc$handle,
    machine$names,
    machine$weights,
    machine$steps
  ))
  on.exit(.Call(C_machine_free, engine), add = TRUE)
  run_checks(machine$always, state, tc, "Before any action,")
  label <- label_of("stateful_round")
  case <- tc$state
  step <- 0L
  rejected <- FALSE
  while (
    (i <- or_stop(.Call(C_machine_next, tc$handle, engine, label, rejected))) >
      0L
  ) {
    action <- machine$actions[[i]]
    step <- step + 1L
    case$path <- c(case$path, i)
    repeat_failure(tc)
    if (tc$wants_output) {
      scope_draws(tc, NULL)
      tc$note(paste0("Step ", step, ": ", machine$names[[i]]))
      scope_draws(tc, action$draws, "  ")
    }
    rejected <- tryCatch(
      {
        call_step(action$fn, action$takes_tc, state, tc)
        FALSE
      },
      hegel_assume_failed = function(e) TRUE
    )
    if (rejected) {
      tc$note("(skipped)")
      ran$skipped[[i]] <- ran$skipped[[i]] + 1L
    } else {
      ran$finished[[i]] <- TRUE
    }
    run_checks(machine$always, state, tc, "Then")
    remember_pass(tc)
  }

  # A failure from here on is not down to the last action.
  case$path <- NULL
  if (!is.null(finish)) {
    finish <- NULL
    run_checks(list(machine$finish), state, tc, "Then")
  }
}

# While it looks for the smallest failure, Hegel can run the same few actions thousands of
# times. Each failure is slow in testthat, as it records a backtrace. If the actions don't
# draw anything, the same ones should always do the same, so once they have failed often
# enough, give that failure again without running the last one.
#
# Hegel checks early on whether a failure happens every time, so wait until it has. If
# actions that failed ever pass, stop doing this for the rest of the run. A case that will
# be shown is always run too.
KNOWN_AFTER <- 50L

repeat_failure <- function(tc) {
  state <- tc$state
  if (tc$wants_output || state$drew || state$varies || !length(state$known)) {
    return()
  }
  known <- state$known[[path_key(state$path)]]
  if (!is.null(known) && known$times >= KNOWN_AFTER) {
    signal <- case_signal("hegel_known_failure")
    signal$result <- known$result
    stop(signal)
  }
}

remember_failure <- function(tc, result) {
  state <- tc$state
  if (state$drew || is.null(state$path)) {
    return()
  }
  key <- path_key(state$path)
  times <- state$known[[key]]$times
  state$known[[key]] <- list(
    times = if (is.null(times)) 1 else times + 1,
    result = result
  )
}

# These actions didn't fail this time.
remember_pass <- function(tc) {
  state <- tc$state
  if (state$drew || state$varies || !length(state$known)) {
    return()
  }
  if (!is.null(state$known[[path_key(state$path)]])) {
    state$varies <- TRUE
  }
}

path_key <- function(path) paste(path, collapse = " ")

run_checks <- function(checks, state, tc, when) {
  for (check in checks) {
    if (tc$wants_output) {
      scope_draws(tc, check$draws)
      run_noted_check(check, state, tc, when)
    } else {
      call_step(check$fn, check$takes_tc, state, tc)
    }
  }
}

# Say that it was a check that failed, rather than the action above it.
run_noted_check <- function(check, state, tc, when) {
  passed <- FALSE
  on.exit(if (!passed) tc$note(paste0(when, " `", check$arg, "` failed:")))
  call_step(check$fn, check$takes_tc, state, tc)
  passed <- TRUE
}

# A test whose actions never run would pass without testing anything.
warn_if_never_run <- function(names, ran) {
  never <- names[!ran$finished & ran$skipped >= 10L]
  if (!length(never)) {
    return()
  }
  warning(
    "`tc$assume()` or a filter skipped these actions every time, so they weren't tested: ",
    paste0("`", never, "`", collapse = ", "),
    ".",
    call. = FALSE
  )
}

# An environment, so that actions can change it in place.
as_state <- function(x) {
  if (is.environment(x)) {
    return(x)
  }
  if (
    !is.list(x) || (length(x) && (is.null(names(x)) || !all(nzchar(names(x)))))
  ) {
    invalid_argument("`start` must return a named list or an environment.")
  }
  list2env(x, parent = emptyenv())
}

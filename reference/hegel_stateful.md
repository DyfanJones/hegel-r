# Test a sequence of actions

For code that remembers things between calls, such as a connection, a
cache or a file. You describe the actions and what should always be
true. Hegel makes up sequences of actions, and if one breaks, shrinks it
to the few that matter.

## Usage

``` r
hegel_stateful(
  start,
  actions,
  always = NULL,
  finish = NULL,
  ...,
  steps = 50,
  weights = NULL,
  settings = NULL,
  reproduce_failure = NULL
)
```

## Arguments

- start:

  A function that returns a new state: a named list, or an environment.
  It can take a [test
  case](https://dyfanjones.github.io/hegel-r/reference/test_case.md), to
  draw values from.

- actions:

  A named list of functions. Each takes the state, and a [test
  case](https://dyfanjones.github.io/hegel-r/reference/test_case.md) if
  it needs to draw values.

- always:

  A function, or a named list of them, that checks what should be true
  after every action. Each takes the state. Returning `FALSE` is a
  failure too.

- finish:

  A function that takes the state and cleans up, such as by closing a
  connection. It runs at the end of every test case, even one that
  fails.

- ...:

  Settings, passed to
  [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).
  They take priority over `settings`.

- steps:

  The most actions in one test case.

- weights:

  How often to pick each action compared with the others, as in
  `c(add = 3)`. Actions you leave out have a weight of 1. This is a
  guide and not an exact share, as Hegel also turns some actions off for
  part of a test case. It makes little difference if there are only two
  or three actions.

- settings:

  Settings from
  [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).

- reproduce_failure:

  One or more codes from earlier failures.

## Value

`NULL`, invisibly. There is a warning if an action was skipped every
time, as it wasn't tested.

## Details

For each test case, `start` makes a new state. Then Hegel picks an
action, runs it, and runs the checks in `always`, up to `steps` times.
The checks also run before the first action.

A test usually compares the real thing with a simple version of it that
you know is right, such as a list. Keep both in the state.

## The state

Actions change the state in place, as in
`state$count <- state$count + 1`. There is no need to return it.

## Actions that don't always apply

Start the action with `tc$assume()`. If the condition is `FALSE`, Hegel
skips the action and picks another. Do this before changing anything.

    remove = function(state, tc) {
      tc$assume(length(state$names) > 0)
      name <- tc$draw(gs_sampled_from(state$names))
      ...
    }

## See also

[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
for testing one input at a time.

## Examples

``` r
# A basket with a bug: emptying it doesn't reset the count
new_basket <- function() {
  items <- character()
  count <- 0
  list(
    add = function(x) {
      items <<- c(items, x)
      count <<- count + 1
    },
    empty = function() items <<- character(),
    size = function() count
  )
}

try(hegel_stateful(
  start = function() list(basket = new_basket(), expected = 0),
  actions = list(
    add = function(state, tc) {
      item <- tc$draw(gs_text())
      state$basket$add(item)
      state$expected <- state$expected + 1
    },
    empty = function(state) {
      state$basket$empty()
      state$expected <- 0
    }
  ),
  always = function(state) {
    stopifnot(state$basket$size() == state$expected)
  }
))
#> Error in test_fn(state) : Step 1: add
#>   item <- ""
#> Step 2: empty
#> Then `always` failed:
#> state$basket$size() == state$expected is not TRUE
#> 
#> To reproduce this failure, add this argument to hegel_stateful():
#>     reproduce_failure = "AXic42IAAi5GEMnIyAhnMrCgigAZAAW3ADk="
```

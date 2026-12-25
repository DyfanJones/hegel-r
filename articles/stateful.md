# Testing a sequence of actions

``` r

library(hegel)
```

Some code remembers things between calls: a connection, a cache, a
shopping basket. Each call can work on its own, yet break after another
one.
[`hegel_stateful()`](https://dyfanjones.github.io/hegel-r/reference/hegel_stateful.md)
finds those bugs by making up the order that things happen in.

## An example

This basket has a bug. Emptying it doesn’t reset the count.

``` r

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
```

Describe how to start, what can happen, and what should always be true:

``` r

hegel_stateful(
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
)
```

    ## Error in `test_fn()`:
    ## ! Step 1: add
    ##   item <- ""
    ## Step 2: empty
    ## Then `always` failed:
    ## state$basket$size() == state$expected is not TRUE
    ## 
    ## To reproduce this failure, add this argument to hegel_stateful():
    ##     reproduce_failure = "AXic42IAAi5GEMnIyAhnMrCgigAZAAW3ADk="

hegel tried many sequences of up to 50 actions, then removed every step
that didn’t matter. Add something, empty the basket, and the count is
wrong.

## The four parts

- **`start`** makes a new state for each test case. It returns a named
  list.
- **`actions`** are the things that can happen. Each changes the state
  in place, so there is no need to return it. Add `tc` as a second
  argument to draw values.
- **`always`** is checked before the first action, and after every one.
- **`finish`** is optional. It cleans up at the end, such as by closing
  a connection or deleting a file, even after a failure.

## Compare with something simple

In the example, `expected` is just a number. It is a very simple version
of the basket that is easy to get right. This works for most things: a
list can stand in for a database, a cache or a folder of files.

Checks can go in an action as well. Here, a store keeps values by name,
and a list says what should be in it:

``` r

new_store <- function() {
  data <- new.env()
  list(
    put = function(key, value) assign(key, value, envir = data),
    get = function(key) get(key, envir = data),
    delete = function(key) rm(list = key, envir = data),
    keys = function() ls(data)
  )
}

hegel_stateful(
  start = function() list(store = new_store(), expected = list()),
  actions = list(
    put = function(state, tc) {
      key <- tc$draw(gs_sampled_from(letters))
      value <- tc$draw(gs_integers())
      state$store$put(key, value)
      state$expected[[key]] <- value
    },
    get = function(state, tc) {
      tc$assume(length(state$expected) > 0)
      key <- tc$draw(gs_sampled_from(names(state$expected)))
      stopifnot(identical(state$store$get(key), state$expected[[key]]))
    },
    delete = function(state, tc) {
      tc$assume(length(state$expected) > 0)
      key <- tc$draw(gs_sampled_from(names(state$expected)))
      state$store$delete(key)
      state$expected[[key]] <- NULL
    }
  ),
  always = function(state) {
    stopifnot(setequal(state$store$keys(), names(state$expected)))
  }
)
```

## Actions that don’t always apply

You can’t delete from an empty store. `tc$assume()` skips an action when
it doesn’t apply, and hegel picks another. Put it first, before anything
changes.

If an action is skipped every time, you get a warning, because it wasn’t
tested.

## Actions that matter more

With many actions, the one you care about may not come up often.
`weights = c(put = 5)` picks `put` more often than the others.

## Things from earlier actions

`delete` needs a key that an earlier `put` made. Keep track of them in
the state, and pick one with
[`gs_sampled_from()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md),
as above.

## In your package’s tests

``` r

test_that("the store agrees with a list", {
  hegel_stateful(
    start = ...,
    actions = ...,
    always = function(state) {
      expect_setequal(state$store$keys(), names(state$expected))
    }
  )
})
```

Settings work as they do for
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md),
and `steps` sets the most actions in a test case. One run can be
thousands of actions, so for anything slow, such as a web service, lower
both: `test_cases = 20, steps = 10`. Use a local stand-in for the
service, not the real thing.

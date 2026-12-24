# The test case

Your test function receives a test case, usually called `tc`. Use it to
draw values and to tell Hegel about the test. It only works while the
test function is running.

## Methods

- `tc$draw(generator, name = NULL)`:

  Draw a value from a generator. If the test fails, the value is shown
  as `name <- value`. The name comes from the variable you assign it to.
  If the draw can happen more than once, such as in a loop, or you give
  a name yourself, it is numbered: `x_1`, `x_2`. Draws that aren't
  assigned are `draw_1`, `draw_2`.

- `tc$draw_silent(generator)`:

  Draw a value without showing it.

- `tc$assume(condition)`:

  Discard this test case unless `condition` is `TRUE`. If you discard
  too many, the run stops with an error, so prefer a generator that only
  makes valid values.

- `tc$reject()`:

  Discard this test case.

- `tc$note(message)`:

  Add a message to the output for a failure.

- `tc$target(score, label = "")`:

  Ask Hegel to look for inputs that make `score` larger.

- `tc$event(label)`, `tc$event_value(label, value)`:

  Record something for the summary shown with `show_statistics = TRUE`.

## Examples

``` r
hegel_test(function(tc) {
  x <- tc$draw(gs_integers(-100, 100))
  y <- tc$draw(gs_integers(-100, 100))
  tc$assume(y != 0)
  tc$note(paste("ratio:", x / y))
  stopifnot(all.equal((x / y) * y, x))
})
```

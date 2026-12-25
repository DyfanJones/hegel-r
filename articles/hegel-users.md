# If you know Hegel or Hypothesis

hegel runs on the same engine as Hegel’s other frontends, and the API
follows them.

| Python | R |
|----|----|
| `@hegel.test` on a function of `tc` | `hegel_test(function(tc) ...)` |
| `gs.integers()`, `gs.text()`, … | [`gs_integers()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md), [`gs_text()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md), … |
| `tc.draw()`, `tc.assume()`, `tc.note()`, `tc.target()`, … | `tc$draw()`, `tc$assume()`, `tc$note()`, `tc$target()`, … |
| `gs.integers().map(f)` | `gs_integers() \|> gs_map(f)` |
| `hegel.test(test_cases=500)` | `hegel_test(..., test_cases = 500)` |
| `hegel.Settings(...)` | `hegel_settings(...)` |
| `@hegel.reproduce_failure("...")` | `reproduce_failure = "..."` |
| `@hegel.explicit_test_case(x=1)` | `explicit_test_cases = list(list(x = 1))` |
| `hegel.StateMachine` | [`hegel_stateful()`](https://dyfanjones.github.io/hegel-r/reference/hegel_stateful.md) |
| `@hegel.rule()` | a function in `actions` |
| `@hegel.rule(weight=3)` | `weights = c(name = 3)` |
| `@hegel.invariant(always_run=True)` | `always` |

## Different because R is

| Python | R |
|----|----|
| `gs.floats()` | [`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md) |
| `gs.lists()` | [`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md) for atomic vectors, [`gs_lists()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md) for lists |
| `gs.fixed_dicts({"a": ...})` | `gs_tuples(a = ...)`, which gives a named list |
| `temporal.instants()` | [`gs_datetimes()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), which gives `POSIXct` |
| `temporal.times()` | [`gs_times()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), which gives the hms package’s class |
| `temporal.durations()` | [`gs_durations()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), which gives `difftime` in the units you choose |
|  | [`gs_factors()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md), [`gs_data_frames()`](https://dyfanjones.github.io/hegel-r/reference/gs_data_frames.md), and `allow_na = TRUE` for missing values |

There is no decorator.
[`test_that()`](https://testthat.r-lib.org/reference/test_that.html)
finds your tests, so put
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
inside it.

Failures aren’t saved between runs unless you set `database`, because
CRAN doesn’t let packages write to the working directory.

## Not here yet

`deferred()`, and pools of values and several workers in stateful tests.
[DESIGN.md](https://github.com/DyfanJones/hegel-r/blob/main/DESIGN.md)
has the full list.

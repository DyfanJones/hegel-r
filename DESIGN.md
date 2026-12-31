# Design notes

## Structure

    hegel_test()      R: loop, error handling, naming draws
      .Call
    src/bridge.c      C: wrappers, vector building, finalizers
      hegel.h
    libhegel          Rust: generation, shrinking, replay (hegeltest-c)

`src/rust` is a one-line crate that builds `hegeltest-c` as a static
library. We maintain no Rust of our own.

| Files | What they do |
|----|----|
| `R/hegel-test.R`, `R/stateful.R` | The two kinds of test |
| `R/runner.R`, `R/failures.R`, `R/explicit.R`, `R/rng.R` | Run the test function, and report what happened |
| `R/test-case.R`, `R/draw-names.R`, `R/test-name.R` | The `tc` object, and names for draws and tests |
| `R/format-value.R` | Write values as R code |
| `R/generator.R` | What a generator is, and how R asks C to draw |
| `R/gs-*.R` | The generators, with a file for each help page |
| `R/settings.R`, `R/validate.R`, `R/conditions.R` | Settings, argument checks and errors |

To add a generator that C can draw, add its kind to `KINDS` in
`R/generator.R`, and to `draw_kind_t`, `kind_types` and `draw_element()`
in `src/bridge.c`. For others, a
[`do_draw()`](https://dyfanjones.github.io/hegel-r/reference/new_generator.md)
method is enough.

## Decisions

**Plain C, not extendr or savvy.** libhegel already has a C API. A Rust
binding layer would add dependencies, and Hegel’s own Rust library runs
the test as a closure, so R errors could `longjmp` across Rust frames.

**R drives the loop.** R asks for a case, runs the property and reports
the result. No R code runs inside a libhegel call. `Rf_error()` is only
called after libhegel returns.

**The API follows Hegel’s other frontends.** Hegel’s repository has a
plan for keeping them consistent (`plans/frontend-consistency.md`), and
we follow it: a test case passed to the test, the same generator names
and arguments, the same settings, and the same report layout. Where R
differs, we follow R:

| Hegel | Here | Why |
|----|----|----|
| `gs.integers()` | [`gs_integers()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md) | R has no module aliases, and [`text()`](https://rdrr.io/r/graphics/text.html) is taken |
| `floats` | [`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md) | R’s type is double |
| `lists` | [`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md), [`gs_lists()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md) | R has both |
| `fixed_dicts` | `gs_tuples(a = )` | A named list does this job |
| methods: `g.map(f)` | `gs_map(g, f)` | Works with the pipe |
| nothing | `allow_na` | Only R has it |

**The engine owns the settings.** Profiles, `hegel.toml`, `HEGEL_*`
variables and CI detection are all libhegel’s. We only pass on what the
user set, as text, and the engine parses it. There are two exceptions,
both for CRAN: the database is off unless asked for, and inputs are
fixed under `R CMD check` when `NOT_CRAN` isn’t `true`.

**Tests are named from the call stack.** The engine needs a name for
each test, to find its saved failures and to give it inputs of its own
when they are fixed. We look for `test_that()`, `describe()` and `it()`
among the calls that led to the run, and read the description. The key
is the file’s name and that description, without the folder or a line
number, so it is the same on every machine and survives edits above the
test. Several runs in one test are numbered in order. Outside testthat
we use the user’s function, then the line.

**Output goes through the engine.** Drawn values and notes are sent with
`hegel_note()`, and the engine decides when to show them. We don’t use
its pretty printer, as it doesn’t write R code.

**The engine’s output is stored, then shown.** It calls back from inside
its own calls, where using R’s API could `longjmp` across Rust. The
callback only copies the text, and R prints it afterwards.

**`src/hegel-win.def` is needed for R 4.4 and older on Windows.**
Without it, R exports every symbol in the Rust library. That pulls in
imports for about 40 Windows DLLs, some of which don’t exist, and the
package fails to load.

**Generators are S3 objects.** Each kind has a class, its options as
fields, and a
[`do_draw()`](https://dyfanjones.github.io/hegel-r/reference/new_generator.md)
method, like the classes in Hegel’s Python frontend. Packages can add
their own. S7 was the other choice, but tests often build generators
inside the test function, once per test case. Building one takes about 1
µs in S3 and 90 µs in S7.

**Vectors are drawn in C.** This avoids several `.Call`s per element.
Each element is a span, which helps the engine shrink vectors.

**Data frames are drawn by row.** Each row is a span, so the engine can
remove whole rows as it shrinks. Drawing by column would mean making the
same change in every column to remove one row. C draws the rows, unless
a column needs R, such as one made with
[`gs_map()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md).
A
[`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
column only tells us what its values are like and whether they must be
unique.

**Factors, dates and date-times are vectors with attributes.** C makes
the numbers and R adds the class, so they are as fast as any other
vector. The engine picks dates and times, as it aims for awkward ones
such as leap days and clock changes.

**Values are shown as code.**
[`deparse()`](https://rdrr.io/r/base/deparse.html) writes a date as
`structure(20454, class = "Date")`, so we write common types ourselves.
We run the code to check that it gives the same value, and fall back to
[`deparse()`](https://rdrr.io/r/base/deparse.html) if it doesn’t.

**`NA` is opt-in and explicit.** `NA_real_` and `NaN` are separate
options. NaN payloads are normalised, because some would read as `NA` in
R. `-.Machine$integer.max - 1` can’t be generated, because it is R’s
integer `NA`.

**Values are drawn before their `NA` flag.** Otherwise `NA` would be the
simplest value, and failures would shrink to it even when an ordinary
value also fails.

**Failures are grouped by the failing call.** The engine shrinks each
distinct bug separately and needs a stable name for each. Messages often
include the input, so we use the call in the test’s body that failed.

**The test’s own condition is raised.** We add the drawn values to its
message and keep its class and call. We also record which line of the
test function failed, as testthat would otherwise point to the call to
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md).

**Names of draws come from the source.** We look for `x <- tc$draw(...)`
in the test’s body, as Hegel does for Python. Numbering follows Hegel’s
rules. In `x <- f(tc$draw(g))`, `x` isn’t the drawn value, so it is
shown as `draw_1` with a note that it was used for `x`.

**Text can be in Latin-1 if asked.** Code that ignores encodings is a
common bug in packages with C or Rust. `gs_text(encodings = )` is off by
default because most tests aren’t about that. Failures show Latin-1 as
`iconv(...)`, as it would otherwise paste back as UTF-8, and show hidden
characters as escapes.

**No testthat dependency.** Outcomes are signalled with testthat’s
condition classes. `test_that()` records them, and elsewhere a failure
is a normal error.

**No decorator form.** In Python, `@hegel.test` is how the test runner
finds a test. In R, `test_that()` does that, so
[`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
inside it is enough, and there is one way to write a test. A decorator
could be added later without breaking anything.

**Stateful tests are functions, not a class.** Hegel’s other frontends
use a class with rules and invariants.
[`hegel_stateful()`](https://dyfanjones.github.io/hegel-r/reference/hegel_stateful.md)
takes a list of each, as R has no one class system that everyone uses.
The engine still chooses the actions.

- The state is an environment. With a list, an action that forgot to
  return it would lose its changes, and the test would quietly check the
  wrong thing.
- Checks run after every action. Hegel’s default is to run them some of
  the time, which makes it harder to see which action broke something.
- Weights are an argument, `weights = c(add = 3)`, so that an action is
  still a plain function.
- There are no pools. Drawing from what the state holds, with
  [`gs_sampled_from()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md),
  shrank as well in our tests.

## Speed

A test case costs about 20 µs of R, whatever it draws, and the engine
takes 5 to 15 µs for a small value. One `expect_*()` takes over 1,000
µs, so this rarely matters. To keep it low:

- **Set up once per run, not per test case.** Handlers go around the
  whole loop, and a failure leaves the test function the way
  [`base::callCC()`](https://rdrr.io/r/base/callCC.html) does. One `tc`
  serves the run and is cleared between cases. R’s random seed is only
  reset if it was used.
- **Make few calls between R and C.** Each costs 5 to 20 µs with the R
  around it. Simple values, vectors, lists, tuples and rows are each
  drawn in one call. Anything with a function of the user’s is drawn a
  value at a time.

[`gs_recursive()`](https://dyfanjones.github.io/hegel-r/reference/gs_recursive.md)
takes about 9 ms a value, or five times as long as Hegel for Python. The
engine starts again when a value outgrows `max_leaves`, so about seven
items are drawn for each one kept, and each needs several calls to C.

An unlimited
[`gs_datetimes()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
takes about 170 µs a value inside the engine, against 2 µs over one
year, as it searches for clock changes in every time zone.

**Repeated stateful failures are reused.** If the smallest failure takes
seven actions or fewer, one of Hegel’s shrinking steps runs it about
2,000 times. Hegel for Rust does the same. testthat records a backtrace
for each failed expectation, so this took 10 seconds. If the actions
draw nothing, the same ones should always fail in the same way, so after
50 real failures we give the same result without running the last
action. Any sign that the result varies turns this off. See
`repeat_failure()`.

## Updating Hegel

The C API is in beta, so the version is pinned exactly and the header is
copied from the same release. Run `tools/update-hegel.sh <version>`,
then review the header diff.

## Before CRAN

This can wait until Hegel reaches 1.0, as it can still change in ways
that affect our users.

Run `tools/vendor.sh` so the source package builds offline (about 6.5
MB; CRAN prefers under 10 MB)

Check the Rust version on CRAN’s machines (Hegel needs 1.86). In
December 2026 the oldest was 1.91.1

Credit the authors of all vendored crates in `DESCRIPTION`

Explain the `abort`/`exit` symbols, which come from Rust’s standard
library

Mention the one valgrind report, an invalid read inside the `rustix`
crate as it looks up the system clock. It isn’t in our code and looks
like a false positive

Explain why we call [`set.seed()`](https://rdrr.io/r/base/Random.html).
CRAN doesn’t allow changes to the global environment, which is where R
keeps its random seed. Failures can only be repeated and shrunk if the
seed is fixed. withr puts back the user’s seed and kind of generator,
even after an error. Users can choose the seed in a test, or vary it
with
[`gs_seeds()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md),
and the help page says so

Check that the name `hegel` is free

Check that the Hegel team are happy with the name

## Not here yet

Hegel’s other frontends have these, and libhegel supports them:

1.  Pools and several workers in stateful tests
2.  `deferred()` generators, for two kinds of value that contain each
    other
3.  Generated time zones, and date-times without one
4.  In
    [`gs_from_lark()`](https://dyfanjones.github.io/hegel-r/reference/gs_from_lark.md),
    imports of your own files, and terminals with a generator
5.  `tc$repeat()`, `tc$clone()` and `tc$set_worker()`
6.  The engine’s pretty printer
7.  Sets and dictionaries, if a good R equivalent turns up
8.  Run logs (`observability`)

And for R itself: text that isn’t valid in its encoding.

## Known problems in Hegel

- **It doesn’t build for webR**, so R-universe’s wasm job fails. In
  0.53.10, `antithesis.rs` uses `sys::fs` under `cfg(unix)`, but
  `sys::fs` is left out for wasm, and Emscripten is both. Using
  `cfg(all(unix, not(target_family = "wasm")))` there is enough for it
  to build and run. Nothing is needed here, so check again after each
  update.
- **Shrinking a stateful test that fails at random can take minutes**,
  until Hegel’s own limit of 300 seconds.

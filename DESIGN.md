# Design notes

## Structure

```
check_property()  R: loop, error handling, reporting
  .Call
src/bridge.c      C: wrappers, vector building, finalizers
  hegel.h
libhegel          Rust: generation, shrinking, replay (hegeltest-c)
```

`src/rust` is a one-line crate that builds `hegeltest-c` as a static library. We
maintain no Rust of our own.

## Decisions

**Plain C, not extendr or savvy.** libhegel already has a C API. A Rust binding
layer would add dependencies, and Hegel's own Rust library runs the test as a
closure, so R errors could `longjmp` across Rust frames.

**R drives the loop.** R asks for a case, runs the property and reports the
result. No R code runs inside a libhegel call. `Rf_error()` is only called after
libhegel returns.

**Vectors are drawn in C.** This avoids several `.Call`s per element. Each
element is a span, which helps the engine shrink vectors.

**`NA` is opt-in and explicit.** `NA_real_` and `NaN` are separate options. NaN
payloads are normalised, because some would read as `NA` in R.
`-.Machine$integer.max - 1` can't be generated, because it is R's integer `NA`.

**Values are drawn before their `NA` flag.** Otherwise `NA` would be the simplest
value, and failures would shrink to it even when an ordinary value also fails.

**Failures are grouped by the failing call.** The engine shrinks each distinct
bug separately and needs a stable name for each. Messages often include the
input, so we use the call in the property's body that failed.

**One bug at a time by default.** Reporting every distinct bug makes the engine run
700 to 1,000 more calls. A failing `expect_equal()` takes about 14 ms, so that
would turn 0.2 seconds into 10. `.all_failures = TRUE` turns it on.

**No testthat dependency.** Outcomes are signalled with testthat's condition
classes. `test_that()` records them, and elsewhere a failure is a normal error.

**Nothing is written to disk.** Hegel stores failures in `./.hegel` by default,
which CRAN doesn't allow. We turn it off and give a `.reproduce` code instead.

**Fixed inputs on CI and CRAN.** New random inputs would make unrelated changes
look broken.

**adorn is optional.** `given()` is a thin wrapper over `check_property()`. It
uses `formals = "replace"`, because a checked property takes no arguments.
Decorator parameters need fixed names, so `given()` is a function that returns a
decorator rather than a decorator itself.

## Updating Hegel

The C API is in beta, so the version is pinned exactly and the header is copied
from the same release. Run `tools/update-hegel.sh <version>`, then review the
header diff.

## Before CRAN

- [ ] Run `tools/vendor.sh` so the source package builds offline (about 6.5 MB;
      CRAN prefers under 10 MB)
- [ ] Check the Rust version on CRAN's machines (Hegel needs 1.86)
- [ ] Credit the authors of all vendored crates in `DESCRIPTION`
- [ ] Explain the `abort`/`exit` symbols, which come from Rust's standard library
- [ ] Mention the one valgrind report, an invalid read inside the `rustix` crate as it
      looks up the system clock. It isn't in our code and looks like a false positive
- [ ] Get adorn on CRAN, or move `given()` elsewhere, and remove `Remotes`
- [ ] Check that the name `hegel` is free, and that the Hegel team are happy with it

## Next

1. Factors, dates, date-times and raw vectors
2. Data frames, with column types and grouping
3. Strings from a regular expression (libhegel supports this)
4. Attributes, names and other encodings
5. Stateful tests (libhegel has a state machine API)
6. Saving failures between runs, if the user asks for it

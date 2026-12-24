# Settings

``` r

library(hegel)
```

Settings control how many inputs to try, whether they are the same each
time, and more. You can give them for one test, one run or a whole
project.

## For one test

``` r

hegel_test(
  function(tc) {
    x <- tc$draw(gs_integers())
    stopifnot(identical(-(-x), x))
  },
  test_cases = 500
)
```

See
[`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md)
for all of them.

## For a project: `hegel.toml`

Put a file called `hegel.toml` in `tests/testthat`:

``` toml
# On your machine
[profiles.development]
test_cases = 200

# On a CI server
[profiles.ci]
test_cases = 50

# When you ask for it
[profiles.nightly]
test_cases = 10000
```

Each section is a **profile**, a named group of settings. hegel uses
`ci` on a CI server and `development` everywhere else. The names of
settings are the same as in
[`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).

hegel looks in the working directory, then in each folder above it. In
`tests/testthat`, the file is found by `devtools::test()` and by
`R CMD check`. At the top of the package, `R CMD check` can’t see it,
because it copies the tests somewhere else.

The file is read once per session, so restart R after you change it.

## For one run: environment variables

Choose a profile:

``` sh
HEGEL_DEFAULT_PROFILE=nightly Rscript -e 'devtools::test()'
```

Or change one setting:

``` sh
HEGEL_TEST_CASES=1000 Rscript -e 'devtools::test()'
```

## In R

You can also make a profile in code, such as in
`tests/testthat/setup.R`:

``` r

register_profile("thorough", hegel_settings(test_cases = 5000))

hegel_test(
  function(tc) {
    x <- tc$draw(gs_integers())
    stopifnot(identical(-(-x), x))
  },
  profile = "thorough"
)
```

`set_default_profile("thorough")` uses it for every test.

## Which one wins

From strongest to weakest:

1.  Arguments to
    [`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
2.  Environment variables, such as `HEGEL_TEST_CASES`
3.  The profile, including any changes to it in `hegel.toml`

So a test that sets `test_cases` itself ignores the other two. Leave it
out unless that test needs it.

## More in Hegel’s documentation

Settings work the same way in every version of Hegel, because the engine
reads them. These pages are written for Python, but the parts on
profiles, `hegel.toml` and environment variables apply to R too:

- [Settings
  tutorial](https://hegel.readthedocs.io/en/latest/tutorial/settings.html)
- [Settings
  reference](https://hegel.readthedocs.io/en/latest/reference/settings.html),
  with every environment variable

One difference is that R doesn’t save failures between runs unless you
set `database`.

# hegel: Property-Based Testing Built on the 'Hegel' Engine

Property-based testing for R. State a property that should hold for all
inputs, and the package generates test cases, looks for a counterexample
and shrinks it to a minimal failing example. Generation and shrinking
are done by 'Hegel' <https://hegel.dev>, a 'Rust' engine derived from
the 'Hypothesis' library for 'Python'. Generators cover R's own edge
cases, such as missing values and zero-length vectors, and failures are
reported as 'testthat' expectations.

## See also

Useful links:

- <https://dyfanjones.github.io/hegel-r/>

- <https://github.com/DyfanJones/hegel-r>

- Report bugs at <https://github.com/DyfanJones/hegel-r/issues>

## Author

**Maintainer**: Dyfan Jones <dyfan.r.jones@gmail.com>

Other contributors:

- Antithesis, LLC (Hegel engine (libhegel) and src/hegel.h)
  \[contributor, copyright holder\]

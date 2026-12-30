# Package index

## Write a test

- [`hegel_test()`](https://dyfanjones.github.io/hegel-r/reference/hegel_test.md)
  : Run a property-based test
- [`hegel_stateful()`](https://dyfanjones.github.io/hegel-r/reference/hegel_stateful.md)
  : Test a sequence of actions
- [`test_case`](https://dyfanjones.github.io/hegel-r/reference/test_case.md)
  : The test case

## Make inputs

Generators describe the values to try. Their names start with `gs_`.

- [`gs_integers()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  [`gs_doubles()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  [`gs_booleans()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  [`gs_weighted_booleans()`](https://dyfanjones.github.io/hegel-r/reference/gs_numbers.md)
  : Numbers and logical values
- [`gs_text()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_characters()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_from_regex()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_binary()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_emails()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_urls()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_domains()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_ip_addresses()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  [`gs_uuids()`](https://dyfanjones.github.io/hegel-r/reference/gs_strings.md)
  : Strings and raw vectors
- [`gs_from_lark()`](https://dyfanjones.github.io/hegel-r/reference/gs_from_lark.md)
  : Text from a grammar
- [`gs_factors()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  [`gs_dates()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  [`gs_datetimes()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  [`gs_times()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  [`gs_durations()`](https://dyfanjones.github.io/hegel-r/reference/gs_dates.md)
  : Factors, dates and times
- [`gs_seeds()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md)
  [`gs_normal()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md)
  [`gs_gamma()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md)
  [`gs_beta()`](https://dyfanjones.github.io/hegel-r/reference/gs_random.md)
  : Random numbers
- [`gs_vectors()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  [`gs_lists()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  [`gs_tuples()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  [`gs_permutations()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  [`gs_subsequences()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  [`gs_samples()`](https://dyfanjones.github.io/hegel-r/reference/gs_collections.md)
  : Vectors, lists and samples
- [`gs_data_frames()`](https://dyfanjones.github.io/hegel-r/reference/gs_data_frames.md)
  : Data frames
- [`gs_just()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_none()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_sampled_from()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_one_of()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_optional()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_map()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_filter()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_flat_map()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_composite()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  [`gs_builds()`](https://dyfanjones.github.io/hegel-r/reference/gs_combinators.md)
  : Choose and combine generators
- [`gs_recursive()`](https://dyfanjones.github.io/hegel-r/reference/gs_recursive.md)
  : Nested values
- [`gs_anything()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md)
  [`gs_any_vector()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md)
  [`gs_any_list()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md)
  [`gs_any_data_frame()`](https://dyfanjones.github.io/hegel-r/reference/gs_anything.md)
  : Any R data
- [`hegel_examples()`](https://dyfanjones.github.io/hegel-r/reference/hegel_examples.md)
  : See what a generator makes
- [`new_generator()`](https://dyfanjones.github.io/hegel-r/reference/new_generator.md)
  [`do_draw()`](https://dyfanjones.github.io/hegel-r/reference/new_generator.md)
  : Make your own kind of generator

## Settings

- [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md)
  : Settings for a run
- [`register_profile()`](https://dyfanjones.github.io/hegel-r/reference/profiles.md)
  [`set_default_profile()`](https://dyfanjones.github.io/hegel-r/reference/profiles.md)
  : Settings profiles
- [`engine_version()`](https://dyfanjones.github.io/hegel-r/reference/engine_version.md)
  : Version of the Hegel engine

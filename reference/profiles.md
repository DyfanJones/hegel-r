# Settings profiles

A profile is a named set of settings. Hegel comes with `base`,
`development`, `ci` and `workload`, and picks `development` or `ci` for
you. You can also define profiles in a `hegel.toml` file.

## Usage

``` r
register_profile(name, settings)

set_default_profile(name)
```

## Arguments

- name:

  Name of the profile.

- settings:

  Settings from
  [`hegel_settings()`](https://dyfanjones.github.io/hegel-r/reference/hegel_settings.md).

## Value

`NULL`, invisibly.

## Examples

``` r
register_profile("thorough", hegel_settings(test_cases = 10000))
hegel_settings(profile = "thorough")
#> <hegel_settings> profile: thorough 
```

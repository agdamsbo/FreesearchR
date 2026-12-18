# Easily launch the FreesearchR app

All data.frames in the global environment will be accessible through the
app.

## Usage

``` r
launch_FreesearchR(
  include_globalenv = TRUE,
  missingness_cutoff = 30,
  data_limit_default = 1000,
  data_limit_upper = 1e+05,
  data_limit_lower = 1,
  check_app_version = TRUE,
  ...
)
```

## Arguments

- include_globalenv:

  flag to include global env (local data) as option when loading data

- missingness_cutoff:

  set default missing cutoff percentage. Default is 30.

- data_limit_default:

  default data set observations limit

- data_limit_upper:

  data set observations upper limit

- data_limit_lower:

  data set observations lower limit

- check_app_version:

  always attempt to check app version against latest release on GitHub.
  Default is FALSE

- ...:

  passed on to
  [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html)

## Value

shiny app

## Examples

``` r
if (FALSE) { # \dontrun{
data(mtcars)
launch_FreesearchR(launch.browser = TRUE, check_app_version=TRUE)
} # }
```

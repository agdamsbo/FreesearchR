# Return the class used for dispatch to shiny_vector_filter formatted using pillar

Return the class used for dispatch to shiny_vector_filter formatted
using pillar

## Usage

``` r
short_class(obj)
```

## Arguments

- obj:

  the object whose class for dispatch should be derived

## Value

a pillar formatted class name

## Examples

``` r
sapply(datasets::iris,short_class)
#> Error: object 'short_class' not found
mtcars |> sapply(short_class)
#> Error: object 'short_class' not found
readr::parse_time(c("01:00:20", "03:00:20", "01:20:20", "08:20:20", "21:20:20", "03:02:20")) |> short_class()
#> Error in short_class(readr::parse_time(c("01:00:20", "03:00:20", "01:20:20",     "08:20:20", "21:20:20", "03:02:20"))): could not find function "short_class"
```

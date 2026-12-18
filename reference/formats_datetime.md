# Recognised datetime formats to try for conversion

Recognised datetime formats to try for conversion

## Usage

``` r
formats_datetime()
```

## Value

vector of recognised datetime formats to try for conversion

## Examples

``` r
as.POSIXct(c("02-01-1992 01:00:20", "02-06-1992 03:00:20", "05-01-1992 01:20:20", "09-01-1992 08:20:20", "02-01-1999 21:20:20", "12-01-1992 03:02:20"),tryFormats=formats_datetime())
#> [1] "1992-01-02 01:00:20 UTC" "1992-06-02 03:00:20 UTC"
#> [3] "1992-01-05 01:20:20 UTC" "1992-01-09 08:20:20 UTC"
#> [5] "1999-01-02 21:20:20 UTC" "1992-01-12 03:02:20 UTC"
as.POSIXct(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20"),tryFormats=formats_datetime())
#> [1] "1992-02-01 01:00:20 UTC" "1992-02-06 03:00:20 UTC"
#> [3] "1992-05-01 01:20:20 UTC" "1992-09-01 08:20:20 UTC"
#> [5] "1999-02-01 21:20:20 UTC" "1992-12-01 03:02:20 UTC"
```

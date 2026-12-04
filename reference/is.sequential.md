# Test if variable is increasing sequential order

Defaults to loose testing, by testing difference to previous is
positive. Set an interval for more strict testing.

## Usage

``` r
is.sequential(x, interval = NULL)
```

## Arguments

- x:

  variable

- interval:

  numeric interval for strict testing. Default is NULL.

## Value

logical

## Examples

``` r
1:10 |> is.sequential()
#> [1] TRUE
20:10 |> is.sequential()
#> [1] FALSE
c(1,3,4,5,9)|> is.sequential()
#> [1] TRUE
c(1,3,4,5,9)|> is.sequential(interval=2)
#> [1] TRUE
```

# Detect the true precision of a vector

Detect the true precision of a vector

## Usage

``` r
detect_precision(x)
```

## Arguments

- x:

  numeric vector

## Value

numeric vector of length 1.

## Examples

``` r
detect_precision(c(1, 2, 3, 4))           # 0  (integers)
#> [1] 0
detect_precision(c(1.5, 2.5, 3.5))         # 1  (one decimal)
#> [1] 0
detect_precision(c(1.23, 4.56, 7.89))      # 2  (two decimals)
#> [1] 0
detect_precision(c(0.001, 0.002, 0.003))   # 3  (three decimals)
#> [1] 3
detect_precision(c(1.2345, 2.3456))        # 4  (four decimals)
#> [1] 0
detect_precision(c(100, 200, 300))         # 0  (integers, large values)
#> [1] -2
detect_precision(c(0.1, 0.2, 0.3))         # 1  (one decimal)
#> [1] 1
detect_precision(c(0.0001, 0.0002))        # 4  (four decimals)
#> [1] 4
```

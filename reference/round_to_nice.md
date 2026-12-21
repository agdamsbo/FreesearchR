# Round steps to nice values

Round steps to nice values

## Usage

``` r
round_to_nice(x)
```

## Arguments

- x:

  numeric vector.

## Value

numeric vector.

## Examples

``` r
round_to_nice(0.003)       # 0.005
#> Error in round_to_nice(0.003): could not find function "round_to_nice"
round_to_nice(0.007)       # 0.01
#> Error in round_to_nice(0.007): could not find function "round_to_nice"
round_to_nice(0.023)       # 0.05
#> Error in round_to_nice(0.023): could not find function "round_to_nice"
round_to_nice(0.067)       # 0.1
#> Error in round_to_nice(0.067): could not find function "round_to_nice"
round_to_nice(0.15)        # 0.2
#> Error in round_to_nice(0.15): could not find function "round_to_nice"
round_to_nice(0.45)        # 0.5
#> Error in round_to_nice(0.45): could not find function "round_to_nice"
round_to_nice(1.23)        # 1
#> Error in round_to_nice(1.23): could not find function "round_to_nice"
round_to_nice(2.7)         # 5
#> Error in round_to_nice(2.7): could not find function "round_to_nice"
round_to_nice(8.5)         # 10
#> Error in round_to_nice(8.5): could not find function "round_to_nice"
round_to_nice(23)          # 25
#> Error in round_to_nice(23): could not find function "round_to_nice"
round_to_nice(67)          # 100
#> Error in round_to_nice(67): could not find function "round_to_nice"
round_to_nice(150)         # 200
#> Error in round_to_nice(150): could not find function "round_to_nice"
round_to_nice(450)         # 500
#> Error in round_to_nice(450): could not find function "round_to_nice"
round_to_nice(1234)        # 1000
#> Error in round_to_nice(1234): could not find function "round_to_nice"
round_to_nice(3500)        # 5000
#> Error in round_to_nice(3500): could not find function "round_to_nice"
```

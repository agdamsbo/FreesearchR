# Detect key slider parameters from numeric vector

Allows to set a maximum number of steps as a guard rail

## Usage

``` r
detect_slider_params(x, max_steps = 100)
```

## Arguments

- x:

  numeric vector

- max_steps:

  maximum number of steps. Deafult is 100.

## Value

list of slider input variables

## Examples

``` r
# Examples
detect_slider_params(c(4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20))
#> Error in detect_slider_params(c(4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14,     15, 16, 17, 18, 19, 20)): could not find function "detect_slider_params"
detect_slider_params(0:10000)
#> Error in detect_slider_params(0:10000): could not find function "detect_slider_params"
detect_slider_params(c(1.5, 2.5, 3.5, 4.5, 5.5))
#> Error in detect_slider_params(c(1.5, 2.5, 3.5, 4.5, 5.5)): could not find function "detect_slider_params"
detect_slider_params(c(0.006, 100))
#> Error in detect_slider_params(c(0.006, 100)): could not find function "detect_slider_params"
```

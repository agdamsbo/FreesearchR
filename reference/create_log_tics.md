# Create summetric log ticks

Create summetric log ticks

## Usage

``` r
create_log_tics(data)
```

## Arguments

- data:

  numeric vector

## Value

numeric vector

## Examples

``` r
c(sample(seq(.1, 1, .1), 3), sample(1:10, 3)) |> create_log_tics()
#>  [1]  0.10  0.17  0.20  0.30  0.33  0.70  1.00  1.43  3.00  3.33  5.00  6.00
#> [13] 10.00
```

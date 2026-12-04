# Determine if any variable in data frame character and contains recognized delimiters

Determine if any variable in data frame character and contains
recognized delimiters

## Usage

``` r
is_splittable(data)
```

## Arguments

- data:

  vector or data.frame

## Value

logical

## Examples

``` r
any(apply(mtcars, 2, is_splittable))
#> [1] FALSE
is_splittable(mtcars)
#>   mpg   cyl  disp    hp  drat    wt  qsec    vs    am  gear  carb 
#> FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE 
data.frame(id=1:6,dt=readr::parse_datetime(c("1992-02-01 01:00:20", "1992-02-06 03:00:20", "1992-05-01 01:20:20", "1992-09-01 08:20:20", "1999-02-01 21:20:20", "1992-12-01 03:02:20"))) |> is_splittable()
#>    id    dt 
#> FALSE FALSE 
```

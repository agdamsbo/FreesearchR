# Returns allowed method given a class

Returns allowed method given a class

## Usage

``` r
method_choices_for(x, dict = cut_methods())
```

## Arguments

- x:

  data variable

- dict:

  dictionary to use. Default is cut_methods().

## Value

logical

## Examples

``` r
mtcars[[1]] |> method_choices_for()
#> Error in method_choices_for(mtcars[[1]]): could not find function "method_choices_for"
```

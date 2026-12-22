# Alternative pivoting method for easily pivoting based on name pattern

This function requires and assumes a systematic naming of variables. For
now only supports one level pivoting. Adding more levels would require
an added "ignore" string pattern or similarly. Example 2.

## Usage

``` r
wide2long(
  data,
  pattern,
  type = c("prefix", "infix", "suffix"),
  id.col = 1,
  instance.name = "instance"
)
```

## Arguments

- data:

  data

- pattern:

  pattern(s) to match. Character vector of length 1 or more.

- type:

  type of match. can be one of "prefix","infix" or "suffix".

- id.col:

  ID column. Will fill ID for all. Column name or numeric index. Default
  is "1", first column.

- instance.name:

  name of the instance. Default is "instance".

## Value

data.frame

## Examples

``` r
data.frame(
  1:20, sample(70:80, 20, TRUE),
  sample(70:100, 20, TRUE),
  sample(70:100, 20, TRUE),
  sample(170:200, 20, TRUE)
) |>
  setNames(c("id", "age", "weight_0", "weight_1", "height_1")) |>
  wide2long(pattern = c("_0", "_1"), type = "suffix")
#>    id age instance weight height
#> 1   1  73        0     88     NA
#> 2   1  NA        1     85    172
#> 3   2  79        0     86     NA
#> 4   2  NA        1     91    191
#> 5   3  77        0     70     NA
#> 6   3  NA        1     87    177
#> 7   4  72        0     95     NA
#> 8   4  NA        1     70    176
#> 9   5  70        0     89     NA
#> 10  5  NA        1     86    184
#> 11  6  75        0     98     NA
#> 12  6  NA        1     71    195
#> 13  7  78        0     93     NA
#> 14  7  NA        1     82    171
#> 15  8  72        0     99     NA
#> 16  8  NA        1     83    173
#> 17  9  74        0    100     NA
#> 18  9  NA        1     82    170
#> 19 10  78        0     74     NA
#> 20 10  NA        1     83    173
#> 21 11  75        0     97     NA
#> 22 11  NA        1     89    197
#> 23 12  73        0     98     NA
#> 24 12  NA        1     97    195
#> 25 13  78        0     78     NA
#> 26 13  NA        1     91    191
#> 27 14  71        0     91     NA
#> 28 14  NA        1     77    192
#> 29 15  79        0     72     NA
#> 30 15  NA        1    100    171
#> 31 16  70        0     85     NA
#> 32 16  NA        1     98    187
#> 33 17  80        0     94     NA
#> 34 17  NA        1     85    181
#> 35 18  75        0     79     NA
#> 36 18  NA        1     77    191
#> 37 19  74        0     74     NA
#> 38 19  NA        1     75    180
#> 39 20  70        0     92     NA
#> 40 20  NA        1     87    197
data.frame(
  1:20, sample(70:80, 20, TRUE),
  sample(70:100, 20, TRUE),
  sample(70:100, 20, TRUE),
  sample(170:200, 20, TRUE)
) |>
  setNames(c("id", "age", "weight_0", "weight_a_1", "height_b_1")) |>
  wide2long(pattern = c("_0", "_1"), type = "suffix")
#>    id age instance weight weight_a height_b
#> 1   1  80        0     90       NA       NA
#> 2   1  NA        1     NA       75      177
#> 3   2  71        0     85       NA       NA
#> 4   2  NA        1     NA       93      200
#> 5   3  76        0     75       NA       NA
#> 6   3  NA        1     NA      100      198
#> 7   4  80        0     86       NA       NA
#> 8   4  NA        1     NA       89      187
#> 9   5  77        0     83       NA       NA
#> 10  5  NA        1     NA       75      178
#> 11  6  74        0     70       NA       NA
#> 12  6  NA        1     NA       97      176
#> 13  7  76        0     76       NA       NA
#> 14  7  NA        1     NA       99      183
#> 15  8  77        0     79       NA       NA
#> 16  8  NA        1     NA       75      174
#> 17  9  78        0     96       NA       NA
#> 18  9  NA        1     NA       93      185
#> 19 10  74        0     73       NA       NA
#> 20 10  NA        1     NA       83      191
#> 21 11  76        0     95       NA       NA
#> 22 11  NA        1     NA       73      192
#> 23 12  77        0     77       NA       NA
#> 24 12  NA        1     NA       70      186
#> 25 13  77        0     98       NA       NA
#> 26 13  NA        1     NA      100      196
#> 27 14  79        0     90       NA       NA
#> 28 14  NA        1     NA       76      176
#> 29 15  71        0     85       NA       NA
#> 30 15  NA        1     NA       87      186
#> 31 16  77        0     74       NA       NA
#> 32 16  NA        1     NA       88      195
#> 33 17  75        0    100       NA       NA
#> 34 17  NA        1     NA       76      174
#> 35 18  77        0     85       NA       NA
#> 36 18  NA        1     NA       77      196
#> 37 19  76        0     91       NA       NA
#> 38 19  NA        1     NA       70      173
#> 39 20  75        0     77       NA       NA
#> 40 20  NA        1     NA       80      184
# Optional filling of missing values by last observation carried forward
# Needed for mmrm analyses
long_missings |>
  # Fills record ID assuming none are missing
  tidyr::fill(record_id) |>
  # Grouping by ID for the last step
  dplyr::group_by(record_id) |>
  # Filling missing data by ID
  tidyr::fill(names(long_missings)[!names(long_missings) %in% new_names]) |>
  # Remove grouping
  dplyr::ungroup()
#> Error: object 'long_missings' not found
```

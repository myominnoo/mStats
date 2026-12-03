# Table of statistics by category

Modelled on Stata's `table`. It gives one or more statistics for each
category of a row variable, optionally split by a second variable across
the columns. The name differs from
[`base::table`](https://rdrr.io/r/base/table.html) on purpose.

## Usage

``` r
table_stat(data, row, var = NULL, statistic = "freq", total = TRUE,
           missing = FALSE)

# S3 method for class 'mstats_table_stat'
print(x, ...)
```

## Arguments

- data:

  A data frame. Group it with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  to put the last grouping variable across the columns; earlier grouping
  variables give separate panels.

- row:

  The variable whose categories run down the rows.

- var:

  A numeric variable to summarise. Needed for any statistic other than
  `freq` and `percent`.

- statistic:

  One or more of `freq`, `percent`, and any of the statistics `tabstat`
  accepts, such as `mean`, `sd` or `median`.

- total:

  Add a total row and, with a column variable, a total column.

- missing:

  Keep missing categories.

- x:

  A result object.

- ...:

  Not used.

## Value

An object with a long-format `table` data frame: one row per cell, with
the category values and labels, then one column per statistic.

## Examples

``` r
table_stat(mtcars, cyl)
#> -------------
#>   cyl | Freq.
#> -------------
#>     4 |    11
#>     6 |     7
#>     8 |    14
#> -------------
#> Total |    32
#> -------------
table_stat(mtcars, cyl, var = mpg, statistic = c("freq", "mean", "sd"))
#> ----------------------------
#>   cyl | Freq.    mean     sd
#> ----------------------------
#>     4 |    11  26.664  4.510
#>     6 |     7  19.743  1.454
#>     8 |    14  15.100  2.560
#> ----------------------------
#> Total |    32  20.091  6.027
#> ----------------------------
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    table_stat(cyl, var = mpg, statistic = "mean")
}
#> Columns: am
#> ------------------------------
#>   cyl |      0       1   Total
#> ------------------------------
#>     4 | 22.900  28.075  26.664
#>     6 | 19.125  20.567  19.743
#>     8 | 15.050  15.400  15.100
#> ------------------------------
#> Total | 17.147  24.392  20.091
#> ------------------------------
```

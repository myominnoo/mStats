# Make a dataset of summary statistics

Modelled on Stata's `collapse`.

## Usage

``` r
collapse_data(data, ..., cw = FALSE)
```

## Arguments

- data:

  A data frame; group it with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  to work within groups.

- ...:

  Named statistics such as `m = mean(x)`. A bare variable means its
  mean.

- cw:

  Drop rows with a missing value in any variable used.

## Details

Statistics: `mean`, `median`, `p1` to `p99`, `sd`, `semean`,
`sebinomial`, `sepoisson`, `sum`, `rawsum`, `count`, `percent`, `max`,
`min`, `iqr`, `first`, `last`, `firstnm` and `lastnm`. `sum` of
all-missing values is 0. Weights are not supported, so `rawsum` equals
`sum`.

## Value

One row per group, sorted by the grouping variables.

## Examples

``` r
collapse_data(mtcars, mpg = mean(mpg), n = count(mpg))
#>        mpg  n
#> 1 20.09062 32
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    collapse_data(mpg = mean(mpg), n = count(mpg), p75 = p75(wt))
}
#> # A tibble: 2 × 4
#>      am   mpg     n   p75
#>   <dbl> <dbl> <int> <dbl>
#> 1     0  17.1    19  3.84
#> 2     1  24.4    13  2.78
```

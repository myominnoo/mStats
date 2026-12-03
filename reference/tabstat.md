# Table of chosen statistics

Modelled on Stata's `tabstat`.

## Usage

``` r
tabstat(data, ..., statistics = "mean",
        columns = c("variables", "statistics"), total = TRUE,
        missing = FALSE, casewise = FALSE)

# S3 method for class 'mstats_tabstat'
print(x, ...)
```

## Arguments

- data:

  A data frame. Group it by one variable, as with Stata's
  [`by()`](https://rdrr.io/r/base/by.html) option, for a section per
  group and a total.

- ...:

  Numeric variables. All numeric ones when empty.

- statistics:

  Any of mean, n, count, sum, max, min, range, sd, variance, cv, semean,
  skewness, kurtosis, p1, p5, p10, p25, p50, median, p75, p90, p95, p99,
  iqr and q.

- columns:

  What goes across the top.

- total:

  For grouped data, add overall statistics.

- missing:

  For grouped data, keep the missing group.

- casewise:

  Use only rows complete on all the variables.

- x:

  A result object.

## Value

An object with a long-format `table` data frame.

## Examples

``` r
tabstat(mtcars, mpg, wt, statistics = c("n", "mean", "sd"))
#> ---------------------------
#> Stats |      mpg         wt
#> ---------------------------
#> n     |       32         32
#> mean  | 20.09062    3.21725
#> sd    | 6.026948  0.9784574
#> ---------------------------
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    tabstat(mpg, wt, statistics = c("n", "mean", "sd"))
}
#> ----------------------------
#> am     |      mpg         wt
#> ----------------------------
#> 0      |                    
#>   n    |       19         19
#>   mean | 17.14737   3.768895
#>   sd   | 3.833966  0.7774001
#> ----------------------------
#> 1      |                    
#>   n    |       13         13
#>   mean | 24.39231      2.411
#>   sd   | 6.166504  0.6169816
#> ----------------------------
#> Total  |                    
#>   n    |       32         32
#>   mean | 20.09062    3.21725
#>   sd   | 6.026948  0.9784574
#> ----------------------------
```

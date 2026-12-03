# Table of descriptive statistics (Table 1)

Modelled on Stata's `dtable`.

## Usage

``` r
dtable(data, ..., factor = NULL, test = FALSE,
       continuous_test = c("regress", "kwallis"),
       factor_test = c("pearson", "fisher"),
       total = TRUE, nolabel = FALSE, digits = 3L)

# S3 method for class 'mstats_dtable'
print(x, ...)
```

## Arguments

- data:

  A data frame. Group it by one variable, as with Stata's
  [`by()`](https://rdrr.io/r/base/by.html) option, for a column per
  group.

- ...:

  Variables to describe; all when empty.

- factor:

  Numeric variables to show as categories.

- test:

  Add a column of p-values comparing the groups.

- continuous_test:

  One-way ANOVA (`"regress"`) or Kruskal–Wallis (`"kwallis"`, without
  the correction for ties, as Stata reports it).

- factor_test:

  Pearson chi-squared or Fisher's exact test.

- total:

  Add a Total column.

- nolabel:

  Show values, not value labels.

- digits:

  Decimal places for means and SDs; percentages get one.

- x:

  A report.

## Details

Continuous variables show mean (SD). Factors, text, logical and labelled
variables show n (%) of the column's non-missing values. The first row
gives each column's sample size and its share of the whole.

## Value

A report with `table`, one row per variable, level and column, and
`tests` when `test = TRUE`.

## Examples

``` r
d <- transform(mtcars, cyl = factor(cyl))
dtable(d, mpg, wt, cyl)
#> --------------------
#>     |          Total
#> --------------------
#> N   |    32 (100.0%)
#> --------------------
#> mpg | 20.091 (6.027)
#> wt  |  3.217 (0.978)
#> cyl |               
#>   4 |     11 (34.4%)
#>   6 |      7 (21.9%)
#>   8 |     14 (43.8%)
#> --------------------
if (requireNamespace("dplyr", quietly = TRUE)) {
  d |> dplyr::group_by(am) |> dtable(mpg, wt, cyl, test = TRUE)
}
#> by am
#> -----------------------------------------------------------
#>     |              0               1           Total   Test
#> -----------------------------------------------------------
#> N   |     19 (59.4%)      13 (40.6%)     32 (100.0%)       
#> -----------------------------------------------------------
#> mpg | 17.147 (3.834)  24.392 (6.167)  20.091 (6.027)  0.000
#> wt  |  3.769 (0.777)   2.411 (0.617)   3.217 (0.978)  0.000
#> cyl |                                                 0.013
#>   4 |      3 (15.8%)       8 (61.5%)      11 (34.4%)       
#>   6 |      4 (21.1%)       3 (23.1%)       7 (21.9%)       
#>   8 |     12 (63.2%)       2 (15.4%)      14 (43.8%)       
#> -----------------------------------------------------------
```

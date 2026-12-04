# Extract model and report data for downstream tools

Access the tabular components of an mStats report and, when the optional
broom package is installed, convert fitted models to tidy coefficient
and model-summary data frames.

## Usage

``` r
report_table(x)
report_stats(x)

# S3 method for class 'mstats_fit'
tidy(x, conf.int = FALSE, conf.level = 0.95,
  exponentiate = FALSE, ...)
# S3 method for class 'mstats_fit'
glance(x, ...)
```

## Arguments

- x:

  An mStats report or fitted model.

- conf.int:

  Include a confidence interval for each coefficient.

- conf.level:

  Confidence level for the intervals, between 0 and 1.

- exponentiate:

  Exponentiate coefficient estimates and confidence limits.

- ...:

  Further arguments; currently ignored.

## Details

`report_table()` returns a report's `table` data frame, and
`report_stats()` returns its `stats` component. They do not format or
modify the data.
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) remains
an alias for the report table.

The broom methods return one row per coefficient or one row per fitted
model, using the conventional `term`, `estimate`, `std.error`,
`statistic`, `p.value`, `conf.low` and `conf.high` columns where
applicable. The broom package is suggested, not required by mStats.

## Value

For `report_table()` and `report_stats()`, the corresponding data frame.
`tidy()` returns a coefficient data frame; `glance()` returns a one-row
model-summary data frame.

## Examples

``` r
fit <- logistic(mtcars, am, wt)
report_table(fit)
#>          term     estimate           se statistic           p        lower
#> 1 (Intercept) 1.694596e+05 7.642739e+05  2.669666 0.007592677 24.552221339
#> 2          wt 1.788183e-02 2.568775e-02 -2.801178 0.005091642  0.001070625
#>          upper
#> 1 1.169611e+09
#> 2 2.986666e-01
report_stats(fit)
#> $n
#> [1] 32
#> 
#> $clusters
#> NULL
#> 
#> $test
#> [1] "LR"
#> 
#> $chi2
#> [1] 24.05365
#> 
#> $df_model
#> [1] 1
#> 
#> $p
#> [1] 9.368857e-07
#> 
#> $ll
#> [1] -9.588042
#> 
#> $ll0
#> [1] -21.61487
#> 
#> $r2_pseudo
#> [1] 0.5564145
#> 
if (requireNamespace("broom", quietly = TRUE)) {
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE)
  broom::glance(fit)
}
#>   nobs    logLik      AIC      BIC df df.residual statistic      p.value
#> 1   32 -9.588042 23.17608 26.10756  2         Inf  24.05365 9.368857e-07
#>   r.squared adj.r.squared sigma
#> 1 0.5564145            NA    NA
```

# Semiparametric Cox Regression for Interval-Censored Data

Fits a semiparametric Cox proportional-hazards model to single-record
interval-censored data using the optional icenReg package. The baseline
hazard is nonparametric. This implementation uses bootstrap standard
errors; its estimates and inference may differ from Stata's EM, OPG, and
OIM methods.

## Usage

``` r
stintcox(data, lower, upper, ..., bs_samples = 100L, weight = NULL,
  nohr = FALSE, level = 95)
```

## Arguments

- data:

  A data frame containing the interval endpoints and predictors.

- lower, upper:

  Numeric lower and upper event-time endpoints. Zero or missing lower
  endpoints indicate left censoring; a missing upper endpoint indicates
  right censoring. Rows with both endpoints missing (or zero lower and
  missing upper endpoint) are omitted.

- ...:

  Bare predictor names or predictor expressions.

- bs_samples:

  Number of bootstrap samples for the covariance estimate. Set to zero
  to skip standard errors.

- weight:

  Optional frequency-weight variable.

- nohr:

  Report log hazard-ratio coefficients rather than hazard ratios.

- level:

  Confidence level for intervals.

## Value

An `mstats_fit` object. Predictions support `"hr"` for hazard ratios and
`"xb"` for log hazard ratios.

## See also

[`stintreg()`](https://myominnoo.github.io/mStats/reference/stintreg.md),
[`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md),
[`icenReg::ic_sp()`](https://rdrr.io/pkg/icenReg/man/ic_sp.html)

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- stintcox(d, lower, upper, age, treatment)
predict(fit)
} # }
```

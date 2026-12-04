# Parametric Regression for Interval-Censored Event Times

Fits parametric models to exact, left-censored, right-censored, and
interval-censored event times. No
[`stset()`](https://myominnoo.github.io/mStats/reference/stset.md) call
is needed. The fit supports exponential, Weibull, lognormal, and
loglogistic distributions. Gompertz, generalized gamma, strata, offsets,
ancillary covariates, and survey weights are not supported.

## Usage

``` r
stintreg(data, lower, upper, ..., distribution = "weibull", time = FALSE,
  nohr = FALSE, tratio = FALSE, vce = "default", cluster = NULL,
  weight = NULL, noconstant = FALSE, level = 95)
```

## Arguments

- data:

  A data frame containing the endpoints and model variables.

- lower, upper:

  Numeric lower and upper event-time endpoints. Equal endpoints
  represent exact times; zero or missing lower endpoints represent left
  censoring; a missing upper endpoint represents right censoring. Rows
  with both endpoints missing, or zero lower and missing upper
  endpoints, are omitted.

- ...:

  Bare predictor names or predictor expressions, such as
  `factor(treatment)`.

- distribution:

  One of `"exponential"`, `"weibull"`, `"lognormal"`, or
  `"loglogistic"`.

- time:

  Fit exponential or Weibull model in the accelerated failure-time
  metric.

- nohr:

  Report coefficients instead of hazard ratios for exponential and
  Weibull PH models.

- tratio:

  Exponentiate coefficients and report time ratios. For exponential and
  Weibull models, also set `time = TRUE`.

- vce:

  Use model-based or robust standard errors.

- cluster:

  Optional cluster identifier for robust standard errors.

- weight:

  Optional frequency-weight variable.

- noconstant:

  Omit the intercept.

- level:

  Confidence level for intervals.

## Value

An `mstats_fit` object. The default prediction is median event time;
`type = "xb"` returns the fitted log-time location.

## See also

[`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md),
[`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md),
[`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)

## Examples

``` r
if (FALSE) { # \dontrun{
fit <- stintreg(d, lower, upper, treatment, distribution = "weibull")
coef(fit)
predict(fit, type = "time")
} # }
```

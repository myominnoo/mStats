# Truncated Poisson regression

Fits a Poisson regression conditional on the response exceeding
specified lower and/or upper truncation points. Modelled on Stata's
`tpoisson`.

## Usage

``` r
tpoisson(data, ..., irr = FALSE, ll = 0, exposure = NULL, ul = Inf,
  offset = NULL, vce = "default", cluster = NULL, weight = NULL,
  noconstant = FALSE, level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  A two-sided model formula, with the count outcome on the left.

- irr:

  Report exponentiated coefficients and confidence intervals.

- ll:

  Nonnegative integer lower truncation point, either one number or a
  column with a point for each row. The model conditions on `y > ll`.

- ul:

  Upper truncation point, either `Inf`, one nonnegative integer, or a
  column with a point for each row. The model conditions on `y < ul`.

- exposure:

  Optional positive exposure column; its log is included as an offset.

- offset:

  Optional numeric offset column. Cannot be combined with `exposure`.

- vce:

  Variance estimator: default or robust.

- cluster:

  Optional cluster identifier for a cluster-robust variance.

- weight:

  Optional frequency-weight column of nonnegative whole numbers.

- noconstant:

  Omit the intercept.

- level:

  Confidence level.

## Details

The conditional log likelihood for observation \\j\\ is the Poisson log
probability at the observed count minus \\\log\Pr(ll_j \< Y_j \<
ul_j)\\. Set `ul = Inf` for left truncation only. The function supports
scalar or row-specific truncation limits, offsets, exposure, frequency
weights, and robust or clustered standard errors. Survey weights are not
implemented. Counts must be whole numbers strictly between the
truncation limits. [`predict()`](https://rdrr.io/r/stats/predict.html)
supports `n`, `ir`, `xb`, and `stdp`; `n` is the unconditional Poisson
mean, and `ir` excludes the offset.

## Value

An `mstats_fit` object with coefficient estimates, the log likelihood,
truncation information, and model statistics.

## Examples

``` r
set.seed(21)
d <- data.frame(x = rnorm(100))
d$y <- pmax(1, rpois(100, exp(-.2 + .4 * d$x)))
fit <- tpoisson(d, y ~ x)
predict(fit, type = "n")
#>   [1] 0.6918277 0.6341384 0.9399848 0.3562017 1.0867502 0.6162227 0.3235620
#>   [8] 0.3969000 0.5471609 0.5356899 0.2577971 0.6839526 0.4494265 0.5666900
#>  [15] 0.6424723 0.8717350 0.6626520 0.7690373 0.4165495 0.4675161 0.6083210
#>  [22] 0.5424767 0.3846887 0.3569441 0.4983681 0.6813572 0.5966620 0.3734797
#>  [29] 0.4271999 0.4242684 0.2972158 0.4702307 0.5407532 0.7187263 0.9067687
#>  [36] 0.5466670 0.9711251 0.5500951 0.8459793 0.8569479 0.5458224 0.3291195
#>  [43] 0.5277925 0.5003929 1.0518275 0.5721417 0.6332158 0.9196299 0.6068062
#>  [50] 0.3549952 0.4445759 0.9484551 0.5009862 0.4787109 0.6471000 0.7427051
#>  [57] 0.5322255 0.4009731 0.7178357 0.7789719 0.4626910 0.7225100 0.2726195
#>  [64] 0.3126213 0.9458774 0.6921469 0.4588510 0.9966843 0.4738086 0.3218520
#>  [71] 0.5743499 0.3717732 0.6274773 0.3051257 0.6298230 0.5512694 0.5700757
#>  [78] 0.7005196 0.4309389 0.5896131 0.7666022 0.6024016 0.4913742 0.5032024
#>  [85] 0.5477702 0.4055577 0.4771895 0.3716216 0.4124534 0.8170213 0.4933619
#>  [92] 0.6515041 0.5929569 0.5454234 0.7705784 0.4480228 0.8785287 0.5254442
#>  [99] 0.5398347 0.2737710
```

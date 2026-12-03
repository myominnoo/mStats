# Checking a fitted model

Modelled on Stata's `estat gof`, `estat classification`, `lroc`,
`lsens`, `estat ic`, `estat vif` and `estat phtest`. Each takes the
fitted model as its first argument, so it works at the end of a pipe.

## Usage

``` r
estat_gof(fit, group = NULL, table = FALSE)
estat_classification(fit, cutoff = 0.5)
lroc(fit, nograph = FALSE)
lsens(fit, nograph = FALSE)
estat_ic(fit, ..., all = FALSE, n = NULL)
estat_vif(fit, uncentered = FALSE)
estat_phtest(fit, detail = FALSE,
             time = c("identity", "log", "km", "rank"))

# S3 method for class 'mstats_gof'
print(x, ...)
# S3 method for class 'mstats_classification'
print(x, ...)
# S3 method for class 'mstats_lroc'
print(x, ...)
# S3 method for class 'mstats_lsens'
print(x, ...)
# S3 method for class 'mstats_ic'
print(x, ...)
# S3 method for class 'mstats_vif'
print(x, ...)
# S3 method for class 'mstats_phtest'
print(x, ...)
```

## Arguments

- fit:

  A fitted model. `estat_gof` takes `logit`, `logistic` and
  `poisson_reg`; `estat_classification`, `lroc` and `lsens` take `logit`
  and `logistic`; `estat_ic` takes any likelihood model; `estat_vif`
  takes `regress`; `estat_phtest` takes `stcox`.

- group:

  Number of quantile groups for the Hosmer–Lemeshow test. By default the
  Pearson test over covariate patterns.

- table:

  List observed and expected counts per group.

- cutoff:

  Predicted probability at or above which an observation is classified
  positive.

- nograph:

  Return the numbers without drawing.

- ...:

  For `estat_ic`, more fitted models to compare. For the print methods,
  ignored.

- all:

  Kept for Stata compatibility; all models are always shown.

- n:

  Number of observations to use in BIC.

- uncentered:

  Uncentered VIFs, for a model without a constant.

- detail:

  Add a test for each covariate.

- time:

  Time scale: analysis time, its log, Kaplan–Meier or rank.

- x:

  A report.

## Details

Logistic statistics are computed per covariate pattern, as Stata does.
Hosmer–Lemeshow groups are cut at Stata's weighted percentiles, so
groups match Stata's even with ties. The area under the ROC curve equals
the Mann–Whitney statistic. `estat_phtest` uses Grambsch and Therneau's
tests on scaled Schoenfeld residuals with the approximate variance, as
Stata does;
[`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
(version 3 and later) uses an exact variance and so gives somewhat
different chi-squared values.

## Value

A report holding its numbers: `table` and `stats` data frames, or for
`lroc` also `area`.

## Examples

``` r
fit <- logistic(mtcars, am ~ wt + hp)
estat_gof(fit)
#> Goodness-of-fit test after logistic model
#> Variable: am
#> 
#> Number of observations = 32
#> Number of covariate patterns = 31
#> Pearson chi2(28) = 14.98
#> Prob > chi2 = 0.9787
estat_gof(fit, group = 4)
#> Goodness-of-fit test after logistic model
#> Variable: am
#> 
#> Number of observations = 32
#> Number of groups = 4
#> Hosmer-Lemeshow chi2(2) = 0.36
#> Prob > chi2 = 0.8355
estat_classification(fit)
#> Logistic model for am
#> 
#> --------------------------
#> Classified |  D  ~D  Total
#> --------------------------
#> +          | 12   1     13
#> -          |  1  18     19
#> --------------------------
#> Total      | 13  19     32
#> --------------------------
#> 
#> Classified + if predicted Pr(D) >= 0.5
#> True D defined as am != 0
#> 
#> Sensitivity                   Pr( +| D)  92.31%
#> Specificity                   Pr( -|~D)  94.74%
#> Positive predictive value     Pr( D| +)  92.31%
#> Negative predictive value     Pr(~D| -)  94.74%
#> False + rate for true ~D      Pr( +|~D)   5.26%
#> False - rate for true D       Pr( -| D)   7.69%
#> False + rate for classified + Pr(~D| +)   7.69%
#> False - rate for classified - Pr( D| -)   5.26%
#> Correctly classified                     93.75%
lroc(fit, nograph = TRUE)
#> Logistic model for am
#> 
#> Number of observations = 32
#> Area under ROC curve   = 0.9838
estat_ic(fit, logistic(mtcars, am ~ wt))
#> Akaike's information criterion and Bayesian information criterion
#> ----------------------------------------------------------------------------
#> Model                     |  N   ll(null)  ll(model)  df       AIC       BIC
#> ----------------------------------------------------------------------------
#> fit                       | 32  -21.61487  -5.029555   3  16.05911  20.45632
#> logistic(mtcars, am ~ wt) | 32  -21.61487  -9.588042   2  23.17608  26.10756
#> ----------------------------------------------------------------------------
#> Note: BIC uses N = number of observations.
estat_vif(regress(mtcars, mpg ~ wt + hp + disp))
#> -------------------------
#> Variable |  VIF     1/VIF
#> -------------------------
#>     disp | 7.32  0.136528
#>       wt | 4.84  0.206415
#>       hp | 2.74  0.365413
#> -------------------------
#> Mean VIF | 4.97          
#> -------------------------
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
estat_phtest(stcox(s, age, sex), detail = TRUE)
#> Test of proportional-hazards assumption
#> Time function: analysis time
#> -------------------------------------------
#>             |      rho  chi2  df  Prob>chi2
#> -------------------------------------------
#> age         | -0.02090  0.07   1     0.7851
#> sex         |  0.12535  2.52   1     0.1125
#> -------------------------------------------
#> Global test |           2.65   2     0.2659
#> -------------------------------------------
```

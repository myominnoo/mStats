# Stepwise model-term selection

Selects formula terms by explicit entry and removal p-value criteria,
following Stata's `stepwise`. The final fitted model, selected terms,
and selection history are returned for inspection.

## Usage

``` r
stepwise(data, formula, pe = NULL, pr = NULL, forward = FALSE,
  lockterm1 = FALSE, lr = FALSE,
  method = c("regress", "logit", "logistic", "poisson_reg", "nbreg"),
  weight = NULL, level = 95)

# S3 method for class 'mstats_stepwise'
print(x, ...)
```

## Arguments

- data:

  A data frame.

- formula:

  A two-sided model formula. Terms are selected as groups; a factor term
  or interaction is entered or removed as a whole.

- pe:

  Entry p-value threshold in (0, 1). A term enters when its test p-value
  is below this threshold.

- pr:

  Removal p-value threshold in (0, 1). A term is removed when its test
  p-value is at least this threshold.

- forward:

  If both criteria are supplied, start from the first locked term (or
  intercept only) and perform forward stepwise selection. Otherwise,
  selection direction follows which criteria are supplied.

- lockterm1:

  Keep the first formula term in every model.

- lr:

  Use likelihood-ratio tests instead of Wald tests. This option is
  unavailable for linear regression.

- method:

  Model family: linear regression, logistic regression, Poisson, or
  negative binomial.

- weight:

  Optional frequency-weight column.

- level:

  Confidence level passed to the final model fit.

- x:

  A stepwise report.

- ...:

  Not used.

## Details

The function requires at least one explicit criterion. Supplying only
`pe` performs forward selection; supplying only `pr` performs backward
elimination. Supplying both performs backward stepwise selection by
default; set `forward = TRUE` to start with forward selection and allow
removal. The default term test is a joint Wald test (an F test for
`regress`, and chi-squared tests for likelihood models). With
`lr = TRUE`, nested likelihood-ratio tests are used. All candidate
models use the analysis sample of the full model. Clustered or robust
variance estimates are not available.

## Value

An `mstats_stepwise` report.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
contains the selected terms, their p-values, degrees of freedom and
locked status; `fit` is the final `mstats_fit`; `history` records each
entry or removal in order.

## Examples

``` r
set.seed(12)
d <- data.frame(x = rnorm(100), z = rnorm(100))
d$y <- 2 * d$x + rnorm(100)
selected <- stepwise(d, y ~ x + z, pe = 0.05)
selected$selected
#> [1] "x"
selected$fit
#> Linear regression
#> Number of obs = 100
#> F(1, 98) = 332.88
#> Prob > F = 0.0000
#> R-squared = 0.7726
#> Adj R-squared = 0.7702
#> Root MSE = 1.006399
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 337.1575   1  337.1575
#> Residual | 99.25827  98   1.01284
#>    Total | 436.4158  99   4.40824
#> ---------------------------------
#> -------------------------------------------------------------------------
#>        Term | Coefficient  Std. err.      t  P>|.|     [95% CI          ]
#> -------------------------------------------------------------------------
#> (Intercept) | -0.02594086  0.1007059  -0.26  0.797  -0.2257884  0.1739067
#>           x |    2.133185  0.1169183  18.25  0.000    1.901164   2.365205
#> -------------------------------------------------------------------------
```

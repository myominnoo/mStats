# Zero-inflated count regression

Fits zero-inflated Poisson or negative-binomial count models, modelled
on Stata's `zip` and `zinb`.

## Usage

``` r
zip(data, ..., inflate = NULL, irr = FALSE, exposure = NULL, offset = NULL,
    vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
    level = 95)
zinb(data, ..., inflate = NULL, irr = FALSE, exposure = NULL, offset = NULL,
     vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
     level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  An outcome then predictors, or an outcome formula.

- inflate:

  A one-sided formula for the inflation equation, such as `~ age + sex`.
  It always has a constant. The default is a constant only.

- irr:

  Exponentiate count-equation coefficients as incidence-rate ratios.

- exposure, offset:

  Positive exposure or an additive log-scale offset.

- vce:

  `"default"` or `"robust"`.

- cluster:

  A variable defining clusters for robust standard errors.

- weight:

  Frequency weights.

- noconstant:

  Omit the count-equation intercept.

- level:

  Confidence level in percent.

## Details

These models combine a structural-zero probability with a count
distribution. The current inflation equation has an intercept only; use
it when a common structural-zero process is appropriate. Missing
observations are excluded consistently from both components.

## Value

An `mstats_fit` object. Its `table` includes count, dispersion (for
`zinb()`) and inflation parameters.

## Examples

``` r
zip(warpbreaks, breaks, wool, irr = TRUE)
#> Warning: estimates may not have converged: check for perfect prediction
#> Zero-inflated Poisson regression
#> Number of obs = 54
#> Wald chi2(1) = 15.95
#> Prob > chi2 = 0.0001
#> Log likelihood = -277.9988
#> ------------------------------------------------------------------------
#>          Term |       IRR   Std. err.      z  P>|.|    [95% CI         ]
#> ------------------------------------------------------------------------
#>   (Intercept) |  31.03704    1.072157  99.44  0.000   29.00521   33.2112
#>         woolB | 0.8138425  0.04197087  -3.99  0.000  0.7356019  0.900405
#> inflate:_cons | -30.36532    534009.8  -0.00  1.000   -1046670   1046610
#> ------------------------------------------------------------------------
#> Inflation equation contains an intercept only.
zinb(MASS::quine, Days, Sex, Age)
#> Zero-inflated negative binomial regression
#> Number of obs = 146
#> Wald chi2(4) = 12.41
#> Prob > chi2 = 0.0145
#> Log likelihood = -553.0503
#> ----------------------------------------------------------------------------
#>          Term | Coefficient  Std. err.      z  P>|.|     [95% CI           ]
#> ----------------------------------------------------------------------------
#>   (Intercept) |    2.714907  0.1993316  13.62  0.000    2.324224     3.10559
#>          SexM |  0.03539306   0.165519   0.21  0.831  -0.2890181   0.3598042
#>         AgeF1 |  -0.2847736  0.2332622  -1.22  0.222  -0.7419591    0.172412
#>         AgeF2 |   0.3406617   0.230922   1.48  0.140   -0.111937   0.7932605
#>         AgeF3 |   0.2746958  0.2409354   1.14  0.254   -0.197529   0.7469206
#>      /lnalpha |   -0.280694  0.1553151  -1.81  0.071  -0.5851059  0.02371795
#> inflate:_cons |   -3.480038  0.8081376  -4.31  0.000   -5.063959   -1.896117
#> ----------------------------------------------------------------------------
#> Inflation equation contains an intercept only.
zip(MASS::quine, Days, Sex, inflate = ~ Age)
#> Zero-inflated Poisson regression
#> Number of obs = 146
#> Wald chi2(1) = 29.60
#> Prob > chi2 = 0.0000
#> Log likelihood = -1197.063
#> ---------------------------------------------------------------------------
#>          Term | Coefficient   Std. err.      z  P>|.|    [95% CI          ]
#> ---------------------------------------------------------------------------
#>   (Intercept) |     2.76116  0.02865343  96.36  0.000      2.705    2.81732
#>          SexM |   0.2219935   0.0408032   5.44  0.000  0.1420207  0.3019663
#> inflate:_cons |   -2.525729   0.7348469  -3.44  0.001  -3.966002  -1.085455
#> inflate:AgeF1 |  -0.1368599   0.9468842  -0.14  0.885  -1.992719   1.718999
#> inflate:AgeF2 |  -0.4187117    1.032626  -0.41  0.685  -2.442622   1.605199
#> inflate:AgeF3 |  -0.2151125      1.0355  -0.21  0.835  -2.244654   1.814429
#> ---------------------------------------------------------------------------
```

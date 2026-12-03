# Introductory logistic regression

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

A yes/no outcome needs a model whose predictions stay between zero and
one. This lesson, inspired by the logistic regression chapter of Alan C.
Acock’s *A Gentle Introduction to Stata* (4th ed.), fits one from start
to finish. Text and code are original. The data are `birthwt` from the
MASS package, a study of low birth weight.

``` r

library(mStats)
library(dplyr)

births <- MASS::birthwt |>
  mutate(smoke = factor(smoke, labels = c("no", "yes")))
```

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html): 189
> births at Baystate Medical Center, 59 of them low birth weight (`low`,
> under 2,500 g). Predictors: mother’s age, mother’s weight (`lwt`) and
> smoking.
>
> **Methods.** Logistic regression models the log odds of low birth
> weight.
> [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md)
> reports odds ratios;
> [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
> gives predicted probabilities; the Hosmer-Lemeshow test, ROC area and
> AIC/BIC assess fit.

## Odds ratios

`low` is 1 for a baby under 2.5 kg.
[`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md)
reports odds ratios;
[`logit()`](https://myominnoo.github.io/mStats/reference/regress.md)
reports the coefficients they come from.

``` r

fit <- logistic(births, low ~ age + lwt + smoke)
fit
#> Logistic regression
#> Number of obs = 189
#> LR chi2(3) = 11.79
#> Prob > chi2 = 0.0081
#> Log likelihood = -111.4397
#> Pseudo R2 = 0.0503
#> -------------------------------------------------------------------------
#>        Term | Odds ratio    Std. err.      z  P>|.|    [95% CI          ]
#> -------------------------------------------------------------------------
#> (Intercept) |   3.928373     3.984398   1.35  0.177  0.5381106   28.67833
#>         age |  0.9617559   0.03147453  -1.19  0.233  0.9020038   1.025466
#>         lwt |  0.9879348  0.006060846  -1.98  0.048  0.9761269  0.9998856
#>    smokeyes |    1.95573    0.6373291   2.06  0.040   1.032574   3.704219
#> -------------------------------------------------------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```

Read an odds ratio as a multiplier. Holding age and the mother’s weight
fixed, the odds of low birth weight among smokers are about twice those
of non-smokers. An odds ratio of one means no association.

## Probabilities are easier to explain

Odds ratios are not probabilities.
[`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
converts the model into average predicted probabilities for each group.

``` r

margins(fit, smoke)
#> Margins (delta method)
#> --------------------------------------------------------------------
#>        At |    Margin   Std. err.     z  P>|.|    [95% CI          ]
#> --------------------------------------------------------------------
#>  smoke=no | 0.2565853  0.04035033  6.36  0.000  0.1775001  0.3356705
#> smoke=yes | 0.3972194  0.05571056  7.13  0.000  0.2880287  0.5064101
#> --------------------------------------------------------------------
```

## How well does it fit?

The Hosmer-Lemeshow test compares observed and predicted counts across
groups of similar risk. A large p-value means no evidence of poor fit.

``` r

estat_gof(fit, group = 10)
#> Goodness-of-fit test after logistic model
#> Variable: low
#> 
#> Number of observations = 189
#> Number of groups = 10
#> Hosmer-Lemeshow chi2(8) = 7.51
#> Prob > chi2 = 0.4826
```

Discrimination is a separate question: can the model rank babies by
risk? [`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md)
reports the area under the ROC curve; `nograph = TRUE` skips the plot.

``` r

lroc(fit, nograph = TRUE)
#> Logistic model for low
#> 
#> Number of observations = 189
#> Area under ROC curve   = 0.6531
```

## Comparing models

Adding a predictor should improve the likelihood enough to justify
itself.
[`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md)
reports information criteria for both fits.

``` r

bigger <- logistic(births, low ~ age + lwt + smoke + ht + ui)
estat_ic(fit)
#> Akaike's information criterion and Bayesian information criterion
#> --------------------------------------------------------
#> Model |   N  ll(null)  ll(model)  df       AIC       BIC
#> --------------------------------------------------------
#> fit   | 189  -117.336  -111.4397   4  230.8794  243.8463
#> --------------------------------------------------------
#> Note: BIC uses N = number of observations.
estat_ic(bigger)
#> Akaike's information criterion and Bayesian information criterion
#> ---------------------------------------------------------
#> Model  |   N  ll(null)  ll(model)  df       AIC       BIC
#> ---------------------------------------------------------
#> bigger | 189  -117.336  -105.8889   6  223.7778  243.2283
#> ---------------------------------------------------------
#> Note: BIC uses N = number of observations.
```

Lower values are better. With few events, resist adding many predictors:
a rough rule is at least ten events per predictor.

## How to read these results, and caveats

- **Odds ratio.** Smokers have 1.96 times the odds of a low-weight baby
  (95% CI 1.03 to 3.70), holding age and weight fixed. An odds ratio
  overstates the risk ratio when the outcome is common (31% here), so do
  not say smokers are “twice as likely”.
- **Probabilities.** The model-based risk is 26% for non-smokers and 40%
  for smokers; these are easier to explain to a non-statistician than
  the odds ratio.
- **Weight and age.** Each extra pound of weight lowers the odds by
  about 1.2% (OR 0.988, p = 0.048); age is not clearly related.
- **Fit and discrimination.** Hosmer-Lemeshow does not reject the model
  (p = 0.48), but the test has low power with 189 births. The ROC area
  of 0.65 is modest: the model ranks babies only a little better than
  chance.
- **Model comparison.** Adding hypertension and uterine irritability
  lowers the AIC (231 to 224) but not the BIC (about 244 in both). With
  59 events, 5 predictors is near the limit of ten events per predictor.
- **Caveats.** Observational data: the odds ratios are associations.
  Smoking is self-reported. Confounders not measured (diet, care)
  remain.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

------------------------------------------------------------------------

Next: [Checking a logistic
model](https://myominnoo.github.io/mStats/articles/checking-a-logistic-model.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

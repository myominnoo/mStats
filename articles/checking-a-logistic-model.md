# Checking a logistic model

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Fitting a model is half the job; the other half is asking whether it
fits. This vignette follows one analysis from start to finish: the low
birth weight data of Hosmer and Lemeshow, distributed as `birthwt` in
the MASS package, with each check done in mStats.

``` r

library(mStats)
library(dplyr)

lbw <- MASS::birthwt |>
  mutate(
    id = row_number(),
    smoke = factor(smoke, levels = 0:1, labels = c("non-smoker", "smoker")),
    race = factor(race, levels = 1:3, labels = c("white", "black", "other")),
    ht = factor(ht, levels = 0:1, labels = c("no", "yes")),
    ui = factor(ui, levels = 0:1, labels = c("no", "yes"))
  )
```

The data hold 189 births; `low` marks a birth weight under 2500 g.

## About the data and the methods

> **Data.** [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html)
> (the Hosmer-Lemeshow low-birth-weight data): 189 births, 59 with birth
> weight under 2,500 g. Predictors: mother’s age, weight, race, smoking,
> previous preterm labour (`ptl`), hypertension and uterine
> irritability.
>
> **Methods.** Logistic regression, then checks: covariate-pattern and
> Hosmer-Lemeshow goodness of fit, classification at a cutoff, ROC,
> influence statistics (Pregibon’s dbeta) and AIC/BIC for model
> comparison.

## Describe the sample first

[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
gives the usual “Table 1”. Group by the column variable, here smoking
during pregnancy. Labelled and factor variables get counts and
percentages; numeric ones get mean (SD):

``` r

lbw |>
  group_by(smoke) |>
  dtable(age, lwt, race, ht, factor = ht, test = TRUE)
#> by smoke
#> ---------------------------------------------------------------------
#>         |       non-smoker            smoker             Total   Test
#> ---------------------------------------------------------------------
#> N       |      115 (60.8%)        74 (39.2%)      189 (100.0%)       
#> ---------------------------------------------------------------------
#> age     |   23.426 (5.468)    22.946 (5.047)    23.238 (5.299)  0.545
#> lwt     | 130.896 (28.427)  128.135 (33.787)  129.815 (30.579)  0.546
#> race    |                                                       0.000
#>   white |       44 (38.3%)        52 (70.3%)        96 (50.8%)       
#>   black |       16 (13.9%)        10 (13.5%)        26 (13.8%)       
#>   other |       55 (47.8%)        12 (16.2%)        67 (35.4%)       
#> ht      |                                                       0.854
#>   no    |      108 (93.9%)        69 (93.2%)       177 (93.7%)       
#>   yes   |         7 (6.1%)          5 (6.8%)         12 (6.3%)       
#> ---------------------------------------------------------------------
```

The test column compares smokers with non-smokers: one-way ANOVA for
numeric variables, Pearson’s chi-squared for categories.

## Fit the model

``` r

fit <- logistic(lbw, low ~ age + lwt + factor(race) + smoke + ptl + ht + ui)
fit
#> Logistic regression
#> Number of obs = 189
#> LR chi2(8) = 33.25
#> Prob > chi2 = 0.0001
#> Log likelihood = -100.7135
#> Pseudo R2 = 0.1417
#> -------------------------------------------------------------------------------
#>              Term | Odds ratio    Std. err.      z  P>|.|    [95% CI          ]
#> -------------------------------------------------------------------------------
#>       (Intercept) |   1.591064     1.916759   0.39  0.700  0.1500526   16.87066
#>               age |  0.9732933   0.03547909  -0.74  0.458  0.9061816   1.045375
#>               lwt |  0.9849321  0.006823514  -2.19  0.028  0.9716487  0.9983972
#> factor(race)black |   3.536789     1.862006   2.40  0.016   1.260315   9.925202
#> factor(race)other |   2.367028     1.039593   1.96  0.050   1.000824   5.598207
#>       smokesmoker |   2.517708     1.009244   2.30  0.021    1.14761   5.523529
#>               ptl |   1.719021    0.5952396   1.56  0.118  0.8720445   3.388628
#>             htyes |   6.256967     4.328382   2.65  0.008   1.612606   24.27725
#>             uiyes |   2.135277    0.9809289   1.65  0.099  0.8677992   5.253991
#> -------------------------------------------------------------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```

## Goodness of fit

Stata computes Pearson’s statistic over covariate patterns, not single
observations; two mothers with identical covariates share a pattern.

``` r

estat_gof(fit)
#> Goodness-of-fit test after logistic model
#> Variable: low
#> 
#> Number of observations = 189
#> Number of covariate patterns = 182
#> Pearson chi2(173) = 179.25
#> Prob > chi2 = 0.3565
```

With continuous covariates nearly every pattern is unique, so the Hosmer
and Lemeshow version groups observations by predicted risk instead:

``` r

fit |> estat_gof(group = 10, table = TRUE)
#> Goodness-of-fit test after logistic model
#> Variable: low
#> 
#> -------------------------------------------------
#> Group |   Prob  Obs_1  Exp_1  Obs_0  Exp_0  Total
#> -------------------------------------------------
#>     1 | 0.0827      0    1.2     19   17.8     19
#>     2 | 0.1276      2    2.0     17   17.0     19
#>     3 | 0.2014      6    3.2     13   15.8     19
#>     4 | 0.2433      1    4.3     18   14.7     19
#>     5 | 0.2792      7    4.9     12   14.1     19
#>     6 | 0.3138      7    5.6     12   13.4     19
#>     7 | 0.3874      6    6.5     13   12.5     19
#>     8 | 0.4829      7    8.2     12   10.8     19
#>     9 | 0.5942     10   10.3      9    8.7     19
#>    10 | 0.8392     13   12.8      5    5.2     18
#> -------------------------------------------------
#> 
#> Number of observations = 189
#> Number of groups = 10
#> Hosmer-Lemeshow chi2(8) = 9.65
#> Prob > chi2 = 0.2903
```

A large p-value says the observed and expected counts agree within
chance.

## Classification and discrimination

At a cutoff of 0.5:

``` r

estat_classification(fit)
#> Logistic model for low
#> 
#> ---------------------------
#> Classified |  D   ~D  Total
#> ---------------------------
#> +          | 21   12     33
#> -          | 38  118    156
#> ---------------------------
#> Total      | 59  130    189
#> ---------------------------
#> 
#> Classified + if predicted Pr(D) >= 0.5
#> True D defined as low != 0
#> 
#> Sensitivity                   Pr( +| D)  35.59%
#> Specificity                   Pr( -|~D)  90.77%
#> Positive predictive value     Pr( D| +)  63.64%
#> Negative predictive value     Pr(~D| -)  75.64%
#> False + rate for true ~D      Pr( +|~D)   9.23%
#> False - rate for true D       Pr( -| D)  64.41%
#> False + rate for classified + Pr(~D| +)  36.36%
#> False - rate for classified - Pr( D| -)  24.36%
#> Correctly classified                     73.54%
```

Sensitivity is low because few mothers have a predicted risk above 0.5.
[`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md) shows
how sensitivity and specificity trade off as the cutoff moves, and
[`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md)
summarises discrimination over all cutoffs:

``` r

lroc(fit)
```

![](checking-a-logistic-model_files/figure-html/roc-1.png)

## Influential observations

[`predict()`](https://rdrr.io/r/stats/predict.html) gives Pregibon’s
influence statistic and the other diagnostics. Because they live in an
ordinary vector, the tidyverse finds the observations worth a closer
look:

``` r

lbw |>
  mutate(p = predict(fit),
         dbeta = predict(fit, type = "dbeta"),
         dx2 = predict(fit, type = "dx2")) |>
  slice_max(dbeta, n = 5) |>
  select(id, low, age, lwt, race, smoke, p, dbeta, dx2)
#>      id low age lwt  race      smoke         p     dbeta      dx2
#> 188  94   0  25  95 white     smoker 0.8392322 0.8912323 5.996056
#> 132  45   0  18  90 white     smoker 0.5726478 0.5360172 3.137791
#> 133  46   0  18  90 white     smoker 0.5726478 0.5360172 3.137791
#> 98   13   0  22  95 other non-smoker 0.7543327 0.4280703 3.451382
#> 28  147   1  21 200 black non-smoker 0.2462416 0.3863414 3.408057
```

Unlike Stata, where these become new variables in the data in memory, R
keeps them separate until you add them with
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html); the
data on disk never change.

## Comparing models

[`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md)
takes several models at once:

``` r

small <- logistic(lbw, low ~ lwt + factor(race) + smoke + ht)
estat_ic(fit, small)
#> Akaike's information criterion and Bayesian information criterion
#> --------------------------------------------------------
#> Model |   N  ll(null)  ll(model)  df       AIC       BIC
#> --------------------------------------------------------
#> fit   | 189  -117.336  -100.7135   9  219.4270  248.6027
#> small | 189  -117.336  -104.1237   6  220.2474  239.6979
#> --------------------------------------------------------
#> Note: BIC uses N = number of observations.
```

The criteria disagree here: the full model has the lower AIC, the
smaller one the lower BIC, because BIC penalises each extra term more
heavily once there are more than a handful of observations.

## How to read these results, and caveats

- **Table 1.** Smokers and non-smokers differ in race (p \< 0.001: 70%
  of smokers are white) but not in age, weight or hypertension. The test
  column is a screen, not proof of balance.
- **Odds ratios.** Hypertension (OR 6.3, CI 1.6 to 24.3) has the largest
  odds ratio but the widest interval (only 12 hypertensive mothers).
  Black mothers have 3.5 times the odds of white mothers, smokers 2.5
  times, and each pound of weight lowers the odds by 1.5%.
- **Goodness of fit.** Neither test rejects the model (covariate-pattern
  p = 0.36, Hosmer-Lemeshow p = 0.29). The covariate-pattern test is
  unreliable when almost every pattern is unique (182 patterns for 189
  women), so lean on the grouped test.
- **Classification.** At a 0.5 cutoff, the model finds only 36% of
  low-weight babies (sensitivity) but correctly rules out 91% of normal
  ones. Accuracy of 74% is barely higher than the 69% you would get by
  calling every baby normal. Choose a cutoff for the use you have in
  mind, not 0.5 by default.
- **Influence.** Observation 94 (a smoker with a predicted risk of 0.84
  who had a normal-weight baby) has the largest dbeta (0.89); check
  these records for errors and refit without them to see if conclusions
  change.
- **AIC and BIC disagree** (AIC favours the full model, BIC the smaller
  one). That means the extra terms add little; prefer the simpler model
  unless you have a subject-matter reason.
- **Caveats.** With 59 events and 8 terms, the model may overfit;
  validate (cross-validation or bootstrap) before using it to predict.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | mStats |
|----|----|
| `dtable age lwt i.race, by(smoke, tests)` | `group_by(d, smoke) \|> dtable(age, lwt, race, test = TRUE)` |
| `estat gof` | `estat_gof(fit)` |
| `estat gof, group(10) table` | `estat_gof(fit, group = 10, table = TRUE)` |
| `estat classification` | `estat_classification(fit)` |
| `lroc`, `lsens` | `lroc(fit)`, `lsens(fit)` |
| `predict db, dbeta` | `mutate(d, db = predict(fit, type = "dbeta"))` |
| `estat ic` | `estat_ic(fit, other)` |

------------------------------------------------------------------------

Next: [Agreement and diagnostic
accuracy](https://myominnoo.github.io/mStats/articles/agreement-and-roc.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

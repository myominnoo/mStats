# An overview of statistical tests

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

A tour of common tests, following UCLA OARC’s module [A statistical
sampler in
Stata](https://stats.oarc.ucla.edu/stata/modules/a-statistical-sampler-in-stata/).
The module uses a file of cars; here the data are `birthwt` from the
MASS package, a study of risk factors for low birth weight in 189
births. Because the data differ, the numbers differ from the module’s.

``` r

library(mStats)
library(dplyr)

bw <- MASS::birthwt |>
  mutate(
    smoke = factor(smoke, levels = 0:1, labels = c("non-smoker", "smoker")),
    race = factor(race, levels = 1:3, labels = c("white", "black", "other"))
  )
```

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html): 189
> births at Baystate Medical Center in 1986 (birth weight, smoking,
> race, mother’s age and weight);
> [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html) for the
> correlation section. Both are teaching datasets.
>
> **Methods.** Two-sample t-test (difference in means), Pearson
> chi-squared and Fisher exact tests (association in a table), Pearson
> correlation, and linear regression. Each test needs the assumptions
> below.

## t-test

Do babies of mothers who smoked weigh less? `ttest` with `by` compares
the two groups:

``` r

ttest(bw, bwt, by = smoke)
#> --------------------------------------------------------------------
#>   Variable | Obs      Mean  Std. err.  Std. dev.   [95% CI         ]
#> --------------------------------------------------------------------
#> non-smoker | 115  3055.696   70.18559   752.6566  2916.659  3194.733
#>     smoker |  74  2771.919     76.681   659.6349  2619.094  2924.744
#>   Combined | 189  2944.587   53.04254   729.2143  2839.952  3049.222
#>       diff |                                      72.75612  494.7973
#> --------------------------------------------------------------------
#> H0: diff = 0
#> t = 2.6529   Degrees of freedom = 187
#> Pr(T < t) = 0.9957
#> Pr(|T| > |t|) = 0.0087
#> Pr(T > t) = 0.0043
```

Babies of smokers average about 2,772 g against 3,056 g for non-smokers,
a difference of roughly 284 g (p = 0.009).

## Chi-squared test

Is smoking related to the mother’s race? Group by the column variable
and ask [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md)
for the test:

``` r

bw |>
  group_by(smoke) |>
  tab(race, chi2 = TRUE)
#> Columns: smoke
#> ---------------------------------
#>  race | non-smoker  smoker  Total
#> ---------------------------------
#> white |         44      52     96
#> black |         16      10     26
#> other |         55      12     67
#> ---------------------------------
#> Total |        115      74    189
#> ---------------------------------
#> Pearson chi2(2) = 21.7790   Pr = 0.000
```

Every cell holds at least ten women, so the chi-squared approximation is
sound. For small tables Fisher’s exact test does not rely on it, and
`exact` asks for it. Here it points the same way:

``` r

bw |>
  group_by(smoke) |>
  tab(race, chi2 = TRUE, exact = TRUE)
#> Columns: smoke
#> ---------------------------------
#>  race | non-smoker  smoker  Total
#> ---------------------------------
#> white |         44      52     96
#> black |         16      10     26
#> other |         55      12     67
#> ---------------------------------
#> Total |        115      74    189
#> ---------------------------------
#> Pearson chi2(2) = 21.7790   Pr = 0.000
#> Fisher's exact = 0.000
```

## Correlation

[`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses only rows with every variable recorded, and
[`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
uses every pair that is complete. They agree when nothing is missing, as
in `birthwt`. The `births` data of the Epi package (500 births in a
London hospital) have ten babies with no gestation recorded, so the two
differ:

``` r

epi_data <- new.env()
data(births, package = "Epi", envir = epi_data)
perinatal <- epi_data$births

correlate(perinatal, bweight, gestwks, matage)
#> (obs=490)
#> ----------------------------------
#>         | bweight  gestwks  matage
#> ----------------------------------
#> bweight |  1.0000                 
#> gestwks |  0.7122   1.0000        
#>  matage |  0.0179   0.0249  1.0000
#> ----------------------------------
```

`obs = TRUE` shows how many births each correlation rests on:

``` r

pwcorr(perinatal, bweight, gestwks, matage, obs = TRUE)
#> ----------------------------------
#>         | bweight  gestwks  matage
#> ----------------------------------
#> bweight |  1.0000                 
#>         |     500                 
#> ----------------------------------
#> gestwks |  0.7122   1.0000        
#>         |     490      490        
#> ----------------------------------
#>  matage |  0.0149   0.0249  1.0000
#>         |     500      490     500
#> ----------------------------------
```

## Regression

The UCLA module drops some cars before fitting. Here the equivalent is
to look at mothers under 35. In R that is a filter:

``` r

young <- bw |> filter(age < 35)

regress(young, bwt, age, lwt)
#> Linear regression
#> Number of obs = 184
#> F(2, 181) = 3.17
#> Prob > F = 0.0443
#> R-squared = 0.0339
#> Adj R-squared = 0.0232
#> Root MSE = 707.4157
#> ----------------------------------
#>   Source |       SS   df        MS
#> ----------------------------------
#>    Model |  3174508    2   1587254
#> Residual | 90579094  181    500437
#>    Total | 93753602  183  512314.8
#> ----------------------------------
#> -----------------------------------------------------------------------
#>        Term | Coefficient  Std. err.      t  P>|.|    [95% CI         ]
#> -----------------------------------------------------------------------
#> (Intercept) |    2454.791   318.6302   7.70  0.000   1826.083  3083.498
#>         age |    -4.36298   11.05827  -0.39  0.694  -26.18268  17.45672
#>         lwt |    4.407169   1.750059   2.52  0.013  0.9540284   7.86031
#> -----------------------------------------------------------------------
```

Stata makes a dummy variable for each level with `tabulate, generate()`.
In R, a factor does it inside the model, using the first level as the
base:

``` r

regress(young, bwt, age, lwt, race)
#> Linear regression
#> Number of obs = 184
#> F(4, 179) = 4.19
#> Prob > F = 0.0029
#> R-squared = 0.0856
#> Adj R-squared = 0.0652
#> Root MSE = 692.0365
#> ----------------------------------
#>   Source |       SS   df        MS
#> ----------------------------------
#>    Model |  8027915    4   2006979
#> Residual | 85725687  179  478914.5
#>    Total | 93753602  183  512314.8
#> ----------------------------------
#> ------------------------------------------------------------------------
#>        Term | Coefficient  Std. err.      t  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------
#> (Intercept) |    2684.963   329.4079   8.15  0.000    2034.94   3334.985
#>         age |   -11.97335   11.08976  -1.08  0.282  -33.85683   9.910134
#>         lwt |    5.109215   1.799891   2.84  0.005    1.55748   8.660951
#>   raceblack |   -478.3086   162.9258  -2.94  0.004   -799.811  -156.8062
#>   raceother |    -224.801   113.2601  -1.98  0.049  -448.2978  -1.304202
#> ------------------------------------------------------------------------
```

## Analysis of variance

[`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
compares mean birth weight across races. `tabulate = TRUE` adds the
group means:

``` r

oneway(young, bwt, race, tabulate = TRUE)
#> Summary of bwt
#> ----------------------------------
#>  race |     Mean  Std. dev.  Freq.
#> ----------------------------------
#> white | 3068.054   704.7272     92
#> black |  2710.56   650.1192     25
#> other | 2805.284   722.1944     67
#> Total | 2923.799   715.7617    184
#> ----------------------------------
#> Analysis of variance
#> --------------------------------------------------------
#>         Source |       SS   df        MS     F  Prob > F
#> --------------------------------------------------------
#> Between groups |  3992331    2   1996166  4.03    0.0195
#>  Within groups | 89761271  181  495918.6                
#>          Total | 93753602  183  512314.8                
#> --------------------------------------------------------
#> Bartlett's equal-variances test: chi2(2) = 0.3725  Prob>chi2 = 0.830
```

With covariates, use
[`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
with a formula. Name the continuous variables, as Stata’s `c.` prefix
does:

``` r

anova_model(young, bwt ~ race + age + lwt, continuous = c("age", "lwt"))
#> Number of obs = 184   R-squared = 0.0856
#> Root MSE = 692.0365   Adj R-squared = 0.0652
#> --------------------------------------------------
#>   Source | Partial SS   df        MS     F  Prob>F
#> --------------------------------------------------
#>    Model |    8027915    4   2006979  4.19  0.0029
#>     race |    4853407    2   2426703  5.07  0.0072
#>      age |   558270.9    1  558270.9  1.17  0.2817
#>      lwt |    3858991    1   3858991  8.06  0.0051
#> Residual |   85725687  179  478914.5              
#>    Total |   93753602  183  512314.8              
#> --------------------------------------------------
```

## How to read these results, and caveats

- **t-test.** Smokers’ babies weigh about 284 g less (95% CI for the
  difference roughly 73 to 495 g, p = 0.009). The sample SDs are similar
  and the groups are not small, so the equal-variance t-test is
  reasonable. The result is crude: smoking and race are related (see
  chi-squared), so part of the gap may reflect race.
- **Chi-squared.** Smoking differs strongly by race (p \< 0.001): 54% of
  white, 38% of black and 18% of “other” mothers smoked. “Pr = 0.000”
  means p \< 0.0005, not zero. With all expected counts above five the
  chi-squared and exact tests agree.
- **Correlation.** Birth weight and gestation correlate at 0.71 across
  490 babies, a strong link; maternal age is close to unrelated (0.02).
  [`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md)
  drops any baby missing any variable (490);
  [`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md)
  uses all available pairs, so its counts differ (500 for pairs without
  gestation).
- **Regression.** In mothers under 35 each extra pound of weight goes
  with about 4.4 g more birth weight (p = 0.013); age is unrelated once
  weight is in. R-squared is only 3%, so the model explains little, and
  the filter drops five mothers, so these results are for women under
  35.
- **Caveats.** A small p-value does not mean a large effect, and many
  tests raise the chance of a false positive. The data are
  observational: the associations are not causal. Check normality
  (histogram) for t-tests on small groups; use
  [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
  or a permutation test if it fails.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R with mStats |
|----|----|
| `ttest bwt, by(smoke)` | `ttest(bw, bwt, by = smoke)` |
| `tabulate race smoke, chi2 exact` | `births \|> group_by(smoke) \|> tab(race, chi2 = TRUE, exact = TRUE)` |
| `correlate bweight gestwks` | `correlate(births, bweight, gestwks)` |
| `pwcorr bweight gestwks, obs` | `pwcorr(births, bweight, gestwks, obs = TRUE)` |
| `regress bwt age lwt` | `regress(births, bwt, age, lwt)` |
| `regress bwt age i.race` | `regress(births, bwt, age, race)` |
| `oneway bwt race, tabulate` | `oneway(births, bwt, race, tabulate = TRUE)` |
| `anova bwt race c.age` | `anova_model(births, bwt ~ race + age, continuous = "age")` |

------------------------------------------------------------------------

Next: [Paired and repeated
measurements](https://myominnoo.github.io/mStats/articles/paired-and-repeated-measurements.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

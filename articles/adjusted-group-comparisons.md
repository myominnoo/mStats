# Comparing groups, with and without adjustment

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

A plain comparison of group means can mislead when the groups differ in
something else that affects the outcome. This R-first lesson is inspired
by the analysis-of-variance chapters of Alan C. Acock’s *A Gentle
Introduction to Stata* (4th ed.). The wording and code are original, and
the data are R’s `birthwt` data of the MASS package (189 births at a
Massachusetts hospital), not the book’s files.

``` r

library(mStats)
library(dplyr)

births <- MASS::birthwt |>
  mutate(race = factor(race, levels = 1:3,
                       labels = c("white", "black", "other")))
```

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html): 189
> births at Baystate Medical Center. `bwt` is birth weight (grams),
> `race` is mother’s race (white, black, other) and `lwt` is mother’s
> weight at her last menstrual period (pounds).
>
> **Methods.** One-way ANOVA compares group means; ANCOVA adds a
> covariate to compare groups at the same covariate value;
> [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
> gives adjusted means;
> [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
> tests a difference between two groups.

## The unadjusted comparison

[`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md)
tests whether birth weight in grams (`bwt`) differs across the three
maternal race groups.

``` r

oneway(births, bwt, race)
#> Analysis of variance
#> --------------------------------------------------------
#>         Source |       SS   df        MS     F  Prob > F
#> --------------------------------------------------------
#> Between groups |  5015725    2   2507863  4.91    0.0083
#>  Within groups | 94953931  186    510505                
#>          Total | 99969656  188  531753.5                
#> --------------------------------------------------------
#> Bartlett's equal-variances test: chi2(2) = 0.6595  Prob>chi2 = 0.719
```

Babies of white mothers are heavier on average. But the groups may also
differ in the mother’s own weight, which affects birth weight, so part
of that gap may be about her weight, not race.

## Adjusting for a covariate

Adding the mother’s weight at her last menstrual period (`lwt`, in
pounds) to the model makes an analysis of covariance. The formula lists
the factor and the covariate, and `continuous` marks the covariate so it
is not treated as a category.

``` r

anova_model(births, bwt ~ race + lwt, continuous = "lwt")
#> Number of obs = 189   R-squared = 0.0853
#> Root MSE = 703.0605   Adj R-squared = 0.0704
#> --------------------------------------------------
#>   Source | Partial SS   df        MS     F  Prob>F
#> --------------------------------------------------
#>    Model |    8525248    3   2841749  5.75  0.0009
#>     race |    5076610    2   2538305  5.14  0.0068
#>      lwt |    3509523    1   3509523  7.10  0.0084
#> Residual |   91444408  185  494294.1              
#>    Total |   99969656  188  531753.5              
#> --------------------------------------------------
```

Compare the sum of squares for `race` with the one-way table: it is 5.02
million before adjustment and 5.08 million after, so it did not fall.
Adjusting for the mother’s weight did not explain the race gap here. The
race groups differ in weight (black mothers are the heaviest), but
weight has a positive link with birth weight, so adjusting for it makes
the gaps slightly larger, not smaller. Whether adjustment shrinks or
widens a gap depends on the data; check it each time.

## Adjusted means

Group means that hold maternal weight at its average are easier to
interpret than coefficients. Fit the same model as a regression and ask
[`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
for each group.

``` r

fit <- regress(births, bwt ~ race + lwt)
margins(fit, race)
#> Margins (delta method)
#> ------------------------------------------------------------------
#>         At |   Margin  Std. err.      t  P>|.|   [95% CI         ]
#> ------------------------------------------------------------------
#> race=white | 3092.285   71.86257  43.03  0.000   2950.51  3234.061
#> race=black | 2640.447   141.0524  18.72  0.000  2362.169  2918.725
#> race=other | 2850.985   87.58817  32.55  0.000  2678.185  3023.785
#> ------------------------------------------------------------------
```

Compare these with the raw means from
[`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md).
The white-black gap grows from about 383 g (raw) to 452 g (adjusted),
and the other group moves up from 2,805 g to 2,851 g.

``` r

births |>
  group_by(race) |>
  tabstat(bwt, lwt, statistics = c("n", "mean"))
#> ---------------------------
#> race   |      bwt       lwt
#> ---------------------------
#> white  |                   
#>   n    |       96        96
#>   mean | 3102.719  132.0521
#> ---------------------------
#> black  |                   
#>   n    |       26        26
#>   mean | 2719.692  146.8077
#> ---------------------------
#> other  |                   
#>   n    |       67        67
#>   mean | 2805.284  120.0149
#> ---------------------------
#> Total  |                   
#>   n    |      189       189
#>   mean | 2944.587  129.8148
#> ---------------------------
```

## Testing a pair of groups

[`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
estimates any linear combination of the coefficients, such as the
difference between the black and other adjusted means.

``` r

lincom(fit, "raceblack - raceother")
#> ------------------------------------------------------------------------------
#>           Combination |  Estimate  Std. err.      t  P>|.|    [95% CI        ]
#> ------------------------------------------------------------------------------
#> raceblack - raceother | -210.5373   169.0787  -1.25  0.215  -544.1077  123.033
#> ------------------------------------------------------------------------------
```

## What to check

- ANCOVA assumes the covariate has the same slope in every group. Test
  that with an interaction, as the diagnostics lesson shows.
- With unequal group sizes, sums of squares depend on the order of
  terms.
  [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
  reports partial sums of squares unless you ask for
  `sequential = TRUE`.

## How to read these results, and caveats

- **Unadjusted.** Birth weight differs by race (F = 4.91, p = 0.008):
  white mothers’ babies average 3,103 g, black 2,720 g, other 2,805 g.
  The equal-variance check (Bartlett p = 0.72) is fine.
- **Adjusted.** After allowing for mother’s weight the race effect is
  still clear (p = 0.007). Adjustment did not shrink the gap; it widened
  it a little. Mother’s weight has its own effect (p = 0.008).
- **Pairs.** Black versus other differs by -211 g (95% CI -544 to 123, p
  = 0.22): the data cannot separate them, and black mothers contribute
  only 26 births.
- **Caveats.** Race is a social category here, standing in for factors
  the data do not contain (diet, care, income), so do not read the gap
  as biological. ANCOVA assumes equal slopes across groups; with several
  pairwise comparisons, adjust the p-values.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

------------------------------------------------------------------------

Next: [Regression diagnostics, interactions and
curves](https://myominnoo.github.io/mStats/articles/regression-diagnostics-and-interactions.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

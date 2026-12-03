# Stratified and curvilinear linear regression

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Linear regression relates a continuous outcome to one or more
predictors. This lesson models systolic blood pressure by age, then asks
three questions an epidemiologist should always ask: is the effect
different for men and women (interaction)? is the relationship really a
straight line (curvature)? and does it hold after adjusting for another
exposure (confounding)? It follows chapters 11 to 13 of
Chongsuvivatwong’s [*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`BP` (epiDisplay) comes from a small cross-sectional survey of 100
adults in a community in 2001. It records systolic and diastolic blood
pressure (`sbp`, `dbp`), sex, birth date, and whether the person adds
salt at the table (`saltadd`; unknown for 20 people). Age is not stored,
so it is computed from the birth date at mid-2001; the survey gives only
the year. Load the data with `data(..., package = )` and do not attach
epiDisplay, which would hide mStats commands.

``` r

library(mStats)
library(dplyr)
library(ggplot2)

data(BP, package = "epiDisplay")
bp <- as_tibble(BP) |>
  mutate(
    sex = factor(sex, levels = c("male", "female")),
    saltadd = factor(saltadd, levels = c("no", "yes")),
    age = as.numeric(as.Date("2001-07-01") - birthdate) / 365.25
  )

summ(bp, age, sbp)
#> -------------------------------------------------------
#> Variable | Obs      Mean  Std. dev.       Min       Max
#> -------------------------------------------------------
#>      age | 100  48.72055   11.25314  25.56331  70.62834
#>      sbp | 100    154.34   39.30076        80       238
#> -------------------------------------------------------
```

## Look first: a scatter plot

``` r

ggplot(bp, aes(age, sbp)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(x = "Age (years)", y = "Systolic blood pressure (mmHg)")
```

![](epi-linear-regression_files/figure-html/scatter-1.png)

Pressure rises with age, with wide scatter around the line. A plot
checks what a model assumes before the model is fitted: roughly linear,
with similar spread at all ages.

## A simple model

``` r

simple <- regress(bp, sbp ~ age)
simple
#> Linear regression
#> Number of obs = 100
#> F(1, 98) = 37.78
#> Prob > F = 0.0000
#> R-squared = 0.2782
#> Adj R-squared = 0.2709
#> Root MSE = 33.55841
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 42546.07   1  42546.07
#> Residual | 110364.4  98  1126.167
#>    Total | 152910.4  99   1544.55
#> ---------------------------------
#> ---------------------------------------------------------------------
#>        Term | Coefficient  Std. err.     t  P>|.|   [95% CI         ]
#> ---------------------------------------------------------------------
#> (Intercept) |    64.58664   14.98299  4.31  0.000  34.85339  94.31989
#>         age |    1.842207  0.2997162  6.15  0.000   1.24743  2.436985
#> ---------------------------------------------------------------------
```

**How to read this.** The `age` coefficient is 1.8: on average, systolic
pressure is 1.8 mmHg higher for each additional year of age. The
confidence interval (about 1.2 to 2.4) is the plausible range of that
slope. R-squared is 0.28: age explains about 28% of the variation in
blood pressure, so most of it is due to other things. The intercept
(about 65 mmHg) is the value at age zero and has no practical meaning
here; it only anchors the line.

## Stratifying: does the slope differ by sex?

An **interaction** lets the age slope differ between men and women. In
the formula, `age * sex` stands for both main effects and their product:

``` r

with_interaction <- regress(bp, sbp ~ age * sex)
with_interaction$table
#>            term    estimate         se statistic            p       lower
#> 1   (Intercept)  78.4994894 22.3140369  3.517942 0.0006663334  34.2064763
#> 2           age   1.4326954  0.4355783  3.289180 0.0014054963   0.5680794
#> 3     sexfemale -30.1407113 29.8177372 -1.010832 0.3146380197 -89.3284519
#> 4 age:sexfemale   0.8620687  0.5941011  1.451047 0.1500266542  -0.3172127
#>        upper
#> 1 122.792503
#> 2   2.297311
#> 3  29.047029
#> 4   2.041350
```

**Reading the table.** `sexfemale` and `age:sexfemale` together describe
how women differ. The product term `age:sexfemale` is the difference in
slope: about 0.86 mmHg per year more for women than men, with an
interval that includes zero. A likelihood-ratio test compares the models
with and without it:

``` r

lrtest(regress(bp, sbp ~ age + sex), with_interaction)
#> Likelihood-ratio test
#> LR chi2(1) = 2.17
#> Prob > chi2 = 0.1408
#> Assumption: regress(bp, sbp ~ age + sex) nested within with_interaction
```

The p-value is about 0.14: no clear evidence that the slope differs by
sex. With 100 people there is little power to detect a modest
difference, so this is “no evidence of”, not “evidence of no”, effect
modification.
[`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
shows predicted pressure for each sex at chosen ages:

``` r

margins(with_interaction, sex, at = list(age = c(40, 60)))
#> Margins (delta method)
#> --------------------------------------------------------------------------
#>                 At |   Margin  Std. err.      t  P>|.|   [95% CI         ]
#> --------------------------------------------------------------------------
#>   sex=male, age=40 | 135.8073   6.561148  20.70  0.000  122.7835  148.8311
#> sex=female, age=40 | 140.1493   5.428942  25.82  0.000   129.373  150.9257
#>   sex=male, age=60 | 164.4612   6.579437  25.00  0.000  151.4011  177.5213
#> sex=female, age=60 | 186.0446   6.670289  27.89  0.000  172.8042   199.285
#> --------------------------------------------------------------------------
```

## Curvature

Blood pressure may rise faster at older ages. A squared term lets the
line bend:

``` r

bend <- regress(bp, sbp ~ age + I(age^2))
lrtest(simple, bend)
#> Likelihood-ratio test
#> LR chi2(1) = 1.14
#> Prob > chi2 = 0.2866
#> Assumption: simple nested within bend
```

The squared term adds little (p about 0.29), so a straight line is a
reasonable summary in this age range.
[`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md)
gives a similar check with no predictor-by-predictor choice, and the
Breusch-Pagan test looks for unequal spread:

``` r

linktest(simple)$table[, c("term", "estimate", "p")]
#>          term      estimate         p
#> 1 (Intercept) -2.031520e+02 0.2992679
#> 2        _hat  3.716624e+00 0.1539001
#> 3      _hatsq -8.914011e-03 0.2951698
estat_hettest(regress(bp, sbp ~ age + sex))
#> Breusch-Pagan/Cook-Weisberg test for heteroskedasticity
#> Assumption: Normal error terms
#> Variable: Fitted values of sbp
#> H0: Constant variance
#> 
#> chi2(1) = 0.00
#> Prob > chi2 = 0.9891
```

Neither shows a problem (the link test’s squared term has p about 0.30,
and the variance test p about 0.99).

## Adjusting for another exposure

Adding salt use asks whether age and sex effects survive allowing for
it:

``` r

adjusted <- regress(bp, sbp ~ age + sex + saltadd)
adjusted
#> Linear regression
#> Number of obs = 80
#> F(3, 76) = 12.75
#> Prob > F = 0.0000
#> R-squared = 0.3347
#> Adj R-squared = 0.3085
#> Root MSE = 30.99641
#> ---------------------------------
#>   Source |       SS  df        MS
#> ---------------------------------
#>    Model | 36737.72   3  12245.91
#> Residual | 73019.08  76  960.7774
#>    Total | 109756.8  79  1389.327
#> ---------------------------------
#> ----------------------------------------------------------------------
#>        Term | Coefficient  Std. err.     t  P>|.|    [95% CI         ]
#> ----------------------------------------------------------------------
#> (Intercept) |    60.93777   16.44767  3.70  0.000   28.17939  93.69615
#>         age |    1.565741  0.3150057  4.97  0.000  0.9383528  2.193129
#>   sexfemale |    3.094165    7.30107  0.42  0.673  -11.44718  17.63551
#>  saltaddyes |    21.95934   7.322835  3.00  0.004   7.374654  36.54403
#> ----------------------------------------------------------------------
```

**How to read this.** People who add salt have systolic pressure about
22 mmHg higher, on average, holding age and sex fixed. The age effect is
about 1.6 mmHg per year, close to the simple model. But the model uses
only 80 people, because 20 have no salt information and are dropped. The
sex coefficient changed from about 12 (p 0.08) to 3 (p 0.7) in this
smaller group, so some of the difference is due to who remained, not
only to salt.

## Caveats and what to do

- **Association, not cause.** This is a cross-sectional survey. Salt use
  may reflect advice given to people with high pressure, so the link
  could run backwards.
- **Missing data shrink the model silently.** Check the number of
  observations after every adjustment (here 100, then 80). Compare the
  complete cases with the whole sample, or use multiple imputation (not
  in mStats; see the mice package).
- **Low power for interactions.** A non-significant interaction with 100
  people does not show that effects are equal. Report the estimate and
  interval for the difference, and avoid dropping a term only because p
  is above 0.05.
- **Extrapolation.** The line covers ages 25 to 71. It says nothing
  about children or the very old, and the intercept at age 0 is not a
  prediction.
- **Many models, one story.** Trying several interactions and curves
  raises the chance of a false finding. Decide the model in advance when
  you can, and report every one you tried.
- **Assumptions.** Linear regression assumes independent observations
  and roughly constant variance. Residual plots,
  [`estat_hettest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  and
  [`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md)
  catch some failures. Clustered or repeated measures need other
  methods.

## Quick reference

| Task | mStats |
|----|----|
| Simple or multiple regression | `regress(data, y ~ x1 + x2)` |
| Interaction | `regress(data, y ~ x1 * x2)` |
| Curved relationship | `regress(data, y ~ x + I(x^2))` |
| Compare nested models | `lrtest(small, big)` |
| Predictions at chosen values | `margins(fit, group, at = list(x = c(40, 60)))` |
| Specification checks | `linktest(fit)`, `estat_hettest(fit)` |

Next: [Generalized linear models: choosing a
link](https://myominnoo.github.io/mStats/articles/epi-glm.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).

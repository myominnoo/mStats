# Counts and rates: Poisson and negative binomial regression

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

When the outcome is a count of events over follow-up time, the natural
measure is a rate, and the natural model is Poisson regression. This
lesson compares death rates between exposure groups, adjusts for age and
calendar period, checks whether the Poisson assumption holds, and shows
what to do if it does not. It follows chapter 19 of Chongsuvivatwong’s
[*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Montana` (epiDisplay) comes from a cohort of smelter workers in Montana
exposed to arsenic. It is already summarised: 114 rows, each a
combination of age group (`agegr`, four bands from 40 to 79), calendar
period (`period`), start of employment (`starting`, before 1925 or
later) and years of arsenic exposure (`arsenic`, four bands). For each
row it gives the deaths from respiratory disease (`respdeath`) and the
person-years of follow-up (`personyrs`). Because rows are groups, not
people, the number of deaths (276 in all) matters more than the number
of rows. Load the data with `data(..., package = )` and do not attach
epiDisplay, which would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Montana, package = "epiDisplay")
montana <- Montana |>
  as_tibble() |>
  mutate(
    agegr = factor(agegr, 1:4, c("40-49", "50-59", "60-69", "70-79")),
    period = factor(period, 1:4, c("1938-49", "1950-59", "1960-69", "1970-77")),
    starting = factor(starting, 1:2, c("pre-1925", "1925 or later")),
    arsenic = factor(arsenic, 1:4, c("<1 yr", "1-4 yrs", "5-14 yrs", "15+ yrs"))
  )
```

## Rates by exposure

A rate is events divided by person-time. Summing deaths and person-years
within each exposure band gives crude rates per 1000 person-years:

``` r

montana |>
  group_by(arsenic) |>
  summarise(deaths = sum(respdeath), person_years = sum(personyrs),
            rate_per_1000 = 1000 * deaths / person_years)
#> # A tibble: 4 × 4
#>   arsenic  deaths person_years rate_per_1000
#>   <fct>     <int>        <dbl>         <dbl>
#> 1 <1 yr       151       93694.          1.61
#> 2 1-4 yrs      55       16376           3.36
#> 3 5-14 yrs     28        8540.          3.28
#> 4 15+ yrs      42        6381.          6.58
```

**Reading the table.** The rate rises with exposure, from about 1.6 per
1000 person-years in the lowest band to about 6.6 in the highest, though
the middle two bands are close. These are crude rates: the groups also
differ in age, and age strongly affects respiratory death.

[`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md)
compares two groups’ rates with an exact interval. Compare the highest
band with the lowest:

``` r

extremes <- montana |>
  filter(arsenic %in% c("<1 yr", "15+ yrs")) |>
  mutate(high = as.integer(arsenic == "15+ yrs"))

ir(extremes, respdeath, high, time = personyrs)
#> Incidence-rate comparison
#> ------------------------------------------------------
#>                |     Exposed    Unexposed        Total
#> ------------------------------------------------------
#>          Cases |          42          151          193
#>    Person-time |      6380.8      93693.7     100074.5
#> Incidence rate | 0.006582247  0.001611635  0.001928563
#> ------------------------------------------------------
#> ---------------------------------------------------------------
#>         Measure |    Estimate      [95% CI            ]  Method
#> ---------------------------------------------------------------
#> Inc. rate diff. | 0.004970612  0.002963422  0.006977803        
#> Inc. rate ratio |    4.084206     2.829584     5.782905   exact
#> Attr. frac. ex. |   0.7551543    0.6465911    0.8270765   exact
#> Attr. frac. pop |   0.1643341                                  
#> ---------------------------------------------------------------
#> Mid-p p-values: lower one-sided = 1.0000, upper = 0.0000
#> Two-sided p-value = 0.0000
```

The incidence rate ratio is 4.1: workers with 15 or more years of
exposure died of respiratory disease at about four times the rate of
those with under a year. The attributable fraction among the exposed
(about 76%) is the share of their deaths that would not occur at the
lower rate, if the difference is causal.

## Adjusting with Poisson regression

To account for age, period and start of employment together, model the
count with a Poisson distribution and tell it the person-time through
`exposure`. It enters as an offset: the model is for the rate, not the
count. With `irr = TRUE`, the coefficients are shown as rate ratios:

``` r

fit <- poisson_reg(montana, respdeath ~ arsenic + agegr + period + starting,
                   exposure = personyrs, irr = TRUE)
fit
#> Poisson regression
#> Number of obs = 114
#> LR chi2(10) = 270.28
#> Prob > chi2 = 0.0000
#> Log likelihood = -162.2599
#> Pseudo R2 = 0.4544
#> -------------------------------------------------------------------------------
#>                  Term |          IRR     Std. err.       z  P>|.|       [95% CI
#> -------------------------------------------------------------------------------
#>           (Intercept) | 0.0001880728  5.360213e-05  -30.10  0.000  0.0001075789
#>        arsenic1-4 yrs |     2.221429     0.3515072    5.04  0.000      1.629081
#>       arsenic5-14 yrs |     1.774349     0.3659193    2.78  0.005      1.184399
#>        arsenic15+ yrs |      2.51391     0.4550917    5.09  0.000       1.76302
#>            agegr50-59 |     4.002814     0.9877011    5.62  0.000      2.467914
#>            agegr60-69 |     8.958273      2.190553    8.97  0.000      5.547295
#>            agegr70-79 |     10.43009      2.818685    8.68  0.000      6.141222
#>         period1950-59 |     1.705101     0.3667896    2.48  0.013      1.118524
#>         period1960-69 |     1.987878     0.4260686    3.21  0.001      1.306017
#>         period1970-77 |     1.932607     0.4455191    2.86  0.004      1.230037
#> starting1925 or later |     1.668054     0.2551329    3.35  0.001      1.235995
#> -------------------------------------------------------------------------------
#> ------------------------------------
#>                  Term |            ]
#> ------------------------------------
#>           (Intercept) | 0.0003287946
#>        arsenic1-4 yrs |     3.029159
#>       arsenic5-14 yrs |     2.658154
#>        arsenic15+ yrs |     3.584613
#>            agegr50-59 |     6.492334
#>            agegr60-69 |     14.46663
#>            agegr70-79 |      17.7142
#>         period1950-59 |      2.59929
#>         period1960-69 |     3.025733
#>         period1970-77 |      3.03647
#> starting1925 or later |     2.251145
#> ------------------------------------
```

**How to read this.** Each row is a rate ratio against the first level
of that variable, holding the others fixed. The ratio for 15 or more
years of exposure against under one year is about 2.5, lower than the
crude 4.1: part of the crude gap came from older workers being more
exposed. Age has the strongest effect (a rate ratio near 10 for the
oldest against the youngest). The rate ratios for 1-4 and 5-14 years are
close to each other, so the dose-response is not smooth.

## Does the Poisson assumption hold?

A Poisson model assumes the variance equals the mean. Counts that vary
more than that are **overdispersed**, and standard errors from the plain
Poisson fit would be too small. A goodness-of-fit test compares the
model with the data:

``` r

estat_gof(fit)
#> Goodness-of-fit test after Poisson model
#> Variable: respdeath
#> 
#> Number of observations = 114
#> Deviance goodness-of-fit = 105.7358  Prob > chi2(103) = 0.4070
#> Pearson goodness-of-fit = 105.3614  Prob > chi2(103) = 0.4170
```

**Reading the test.** Both p-values are large (about 0.4), so there is
no sign that the model fits badly or that the variance exceeds the mean.
The deviance is close to its degrees of freedom (106 on 103), the quick
check to remember.

The negative binomial model adds a dispersion parameter, `alpha`. If
counts were overdispersed, it would be above zero:

``` r

nb <- nbreg(montana, respdeath ~ arsenic + agegr + period + starting,
            exposure = personyrs, irr = TRUE)
#> Warning: estimates may not have converged: check for perfect prediction
#> Warning in sqrt(fit$vcov[p + 1L, p + 1L]): NaNs produced
nb$stats[c("alpha", "chi2_alpha", "p_alpha")]
#> $alpha
#> [1] 7.875171e-07
#> 
#> $chi2_alpha
#> [1] 0
#> 
#> $p_alpha
#> [1] 1
```

The estimated `alpha` is essentially zero, and the likelihood-ratio test
of `alpha = 0` is not significant. The negative binomial model reduces
to the Poisson model, with the same rate ratios. That is the expected
outcome when the Poisson model fits.

## Comparing models

[`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md)
compares nested models. Here is whether arsenic exposure improves a
model that already has age, period and start of employment:

``` r

base <- poisson_reg(montana, respdeath ~ agegr + period + starting,
                    exposure = personyrs)
fit_raw <- poisson_reg(montana, respdeath ~ arsenic + agegr + period + starting,
                       exposure = personyrs)
lrtest(base, fit_raw)
#> Likelihood-ratio test
#> LR chi2(3) = 41.14
#> Prob > chi2 = 0.0000
#> Assumption: base nested within fit_raw
```

The test has 3 degrees of freedom (the three exposure bands) and a very
small p-value: arsenic exposure explains variation that age, period and
start do not.

## Caveats and what to do

- **Overdispersion is common in real counts.** Here it is absent, but
  with clinic or area counts it often appears. If
  [`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md)
  rejects, refit with
  [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md),
  or use robust standard errors (`vce = "robust"`) as a first check.
- **The negative binomial can sit on its boundary.** When counts are not
  overdispersed, `alpha` goes to zero and its interval is meaningless,
  as here. Read the likelihood-ratio test of `alpha = 0`, not the
  interval.
- **Person-time must be correct.** Errors in follow-up time shift every
  rate. Check that no group has zero or implausibly small person-years.
- **Grouped data limit what can be adjusted.** Only the variables kept
  in the table can be modelled, and age is in broad bands, so residual
  confounding by age within a band is possible. Use individual-level
  data when it exists.
- **Rate ratios are not risk ratios.** They compare speeds of occurrence
  over follow-up. Do not describe them as “times as likely to die”.
- **Cohort-level exposure.** Occupational cohorts can suffer
  healthy-worker effects: people who stay in dangerous work are fitter.
  Rates compared with the general population can understate harm.

## Quick reference

| Task | mStats |
|----|----|
| Crude rates | `group_by(g) \|> summarise(rate = sum(events) / sum(time))` |
| Rate ratio, two groups | `ir(data, events, exposed, time = person_time)` |
| Poisson regression for rates | `poisson_reg(data, y ~ x, exposure = time, irr = TRUE)` |
| Goodness of fit | `estat_gof(fit)` |
| Overdispersed counts | `nbreg(data, y ~ x, exposure = time, irr = TRUE)` |
| Compare nested models | `lrtest(small, big)` |

Next: [Categorical and ordinal
outcomes](https://myominnoo.github.io/mStats/articles/epi-ordinal-outcomes.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

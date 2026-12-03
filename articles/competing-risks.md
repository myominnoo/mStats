# Competing risks: cumulative incidence and regression

In a competing-risks study, another event can permanently prevent the
event we care about. Treating that competing event as ordinary
right-censoring answers a different question, so it is worth declaring
the event types deliberately.

``` r

library(mStats)
library(dplyr)
```

The `survival` package’s `mgus2` data include progression to plasma-cell
malignancy and death. Create one follow-up time and an event code: 0 for
censoring, 1 for progression, and 2 for death before progression.

``` r

mgus <- survival::mgus2 |>
  mutate(
    follow_up = if_else(pstat == 1, ptime, futime),
    event = if_else(pstat == 1, 1L, if_else(death == 1, 2L, 0L)),
    sex = factor(sex)
  )
s <- stset(mgus, follow_up, failure = event, failure_values = 1)
```

[`stci()`](https://myominnoo.github.io/mStats/reference/stci.md) remains
useful for descriptive survival-time summaries, while
[`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
estimates Fine–Gray subdistribution hazard ratios. State the competing
event with a logical expression rather than modifying the declared
failure indicator.

``` r

fit <- stcrreg(s, age, sex, compete = event == 2)
fit
#> Competing-risks regression
#> Number of obs = 1384
#> Wald chi2(2) = 10.42
#> Prob > chi2 = 0.0054
#> Log likelihood = -789.9624
#> -----------------------------------------------------------------
#> Term |       SHR    Std. err.      z  P>|.|    [95% CI          ]
#> -----------------------------------------------------------------
#>  age | 0.9828481  0.005640872  -3.01  0.003  0.9718541  0.9939664
#> sexM | 0.7712822    0.1432639  -1.40  0.162  0.5359257   1.109998
#> -----------------------------------------------------------------
#> Robust standard errors
#> Failed = 115, competing = 860, censored = 409
```

A subdistribution hazard ratio describes how covariates relate to
cumulative incidence in the presence of the competing event. It is not a
cause-specific hazard ratio, and it is not a relative risk at a chosen
follow-up time.

## Summarise follow-up first

Before modelling, describe the follow-up and rate of the event of
interest:

``` r

s |>
  stsum(by = sex)
#> -------------------------------------------------------------
#> sex   | Time at risk  Incidence rate  Subjects  25%  50%  75%
#> -------------------------------------------------------------
#> F     |   63364.0000       0.0009311       631  312  373    .
#> M     |   66101.0000       0.0008472       753  259    .    .
#> -------------------------------------------------------------
#> Total |  129465.0000       0.0008883      1384  275  373    .
#> -------------------------------------------------------------

s |>
  stptime(by = sex, per = 1000)
#> Estimated person-time and incidence rate
#> 
#> ---------------------------------------------------------
#> sex | Person-time  Failures      Rate   [95% CI         ]
#> ---------------------------------------------------------
#> F   |  63364.0000        59  0.931128  0.721427  1.201784
#> M   |  66101.0000        56  0.847188  0.651979  1.100846
#> ---------------------------------------------------------
```

Unlike Stata’s commands, these functions return ordinary report objects.
Their tables are directly available for a plot or a manuscript table
without a global results state:

``` r

stptime(s, by = sex, per = 1000)$table |>
  select(group, person_time, failures, rate)
#>   group person_time failures      rate
#> 1     F       63364       59 0.9311281
#> 2     M       66101       56 0.8471884
```

## Quick reference

| Stata | R with mStats |
|----|----|
| `stset follow_up, failure(event == 1)` | `stset(d, follow_up, failure = event, failure_values = 1)` |
| `stcrreg age i.sex, compete(event == 2)` | `stcrreg(s, age, sex, compete = event == 2)` |
| `stsum, by(sex)` | `stsum(s, by = sex)` |
| `stptime, by(sex) per(1000)` | `stptime(s, by = sex, per = 1000)` |

------------------------------------------------------------------------

Next: [Graphics: an
introduction](https://myominnoo.github.io/mStats/articles/graphics-introduction.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

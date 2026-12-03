# Survival: from Kaplan-Meier to Cox regression

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Survival analysis studies the time until an event, such as death, when
some people are still event-free at the end of follow-up. This lesson
compares survival between private and public hospitals: first with
Kaplan-Meier curves and a log-rank test, then with Cox regression that
adjusts for stage, socio-economic level and age, and finally checking
the proportional-hazards assumption. It follows chapters 21 and 22 of
Chongsuvivatwong’s [*Analysis of Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

`Compaq` (epiDisplay) follows 1064 cancer patients treated in a public
or a private hospital. For each patient it records the hospital, the
stage of disease at diagnosis, age group, socio-economic level (`ses`),
the follow-up time in years (`year`) and whether the patient died
(`status`, 1 = death, 0 = still alive at the end of follow-up or lost).
In all, 391 patients died. This is an observational comparison, not a
trial, so patients at the two hospitals may differ in more than the
hospital. Load the data with `data(..., package = )` and do not attach
epiDisplay, which would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(Compaq, package = "epiDisplay")
compaq <- as_tibble(Compaq) |>
  mutate(hospital = relevel(factor(hospital), ref = "Public hospital"),
         dead = status)
```

## Declaring survival data

[`stset()`](https://myominnoo.github.io/mStats/reference/stset.md) tells
mStats which column is the follow-up time and which marks the event, as
Stata’s `stset` does. Later commands use it without being told again.

``` r

surv <- stset(compaq, year, failure = dead)
stsum(surv, by = hospital)
#> -----------------------------------------------------------------------------
#> hospital         | Time at risk  Incidence rate  Subjects       25%       50%
#> -----------------------------------------------------------------------------
#> Public hospital  |    3537.0639       0.0913187       781   2.67488  10.53826
#> Private hospital |    1562.4405       0.0435217       283  6.666667         .
#> -----------------------------------------------------------------------------
#> Total            |    5099.5044       0.0766741      1064  3.131006         .
#> -----------------------------------------------------------------------------
#> ----------------------
#> hospital         | 75%
#> ----------------------
#> Public hospital  |   .
#> Private hospital |   .
#> ----------------------
#> Total            |   .
#> ----------------------
```

**How to read this.** For each group: the total time at risk
(person-years), the incidence rate of death per year, the number of
subjects, and the 25th, 50th and 75th percentiles of survival time. A
dot means the percentile was not reached because fewer than that share
of patients died during follow-up. In public hospitals the median
survival is about 10.5 years; in private hospitals not enough patients
died to estimate one.

## Kaplan-Meier estimates

[`sts_list()`](https://myominnoo.github.io/mStats/reference/sts.md)
gives the estimated survival at chosen times;
[`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md)
draws the curves.

``` r

sts_list(surv, by = hospital, at = c(1, 3, 5, 10))
#> Kaplan-Meier survivor function
#> ------------------------------------------------------------------------------
#>                     Group | Time  At risk  Fail  Net lost  Function  Std. err.
#> ------------------------------------------------------------------------------
#>  hospital=Public hospital |    1      696    85         0    0.8912     0.0111
#>  hospital=Public hospital |    3      560   219         2    0.7194     0.0161
#>  hospital=Public hospital |    5      469   309         3    0.6038     0.0175
#>  hospital=Public hospital |   10       64   322       395    0.5099     0.0285
#> hospital=Private hospital |    1      274     9         0    0.9682     0.0104
#> hospital=Private hospital |    3      247    36         0    0.8728     0.0198
#> hospital=Private hospital |    5      224    59         0    0.7915     0.0241
#> hospital=Private hospital |   10       40    67       176    0.6614     0.0467
#> ------------------------------------------------------------------------------
#> -------------------------------------------
#>                     Group | [95% CI       ]
#> -------------------------------------------
#>  hospital=Public hospital |  0.8672  0.9111
#>  hospital=Public hospital |  0.6865  0.7495
#>  hospital=Public hospital |  0.5685  0.6371
#>  hospital=Public hospital |  0.4528  0.5641
#> hospital=Private hospital |  0.9398  0.9833
#> hospital=Private hospital |  0.8281  0.9065
#> hospital=Private hospital |  0.7394  0.8344
#> hospital=Private hospital |  0.5611  0.7439
#> -------------------------------------------
```

``` r

sts_graph(surv, by = hospital)
```

![](epi-survival_files/figure-html/km-plot-1.png)

**Reading the table and plot.** Survival at 5 years is about 60% in
public hospitals and about 79% in private ones, and the private curve
stays above the public one throughout. The intervals narrow with more
patients at risk and widen late in follow-up, when few patients remain
(note the small number at risk at 10 years). The **log-rank test**
compares the whole curves:

``` r

sts_test(surv, hospital)
#> Log-rank test
#> -------------------------------------
#>         hospital | Observed  Expected
#> -------------------------------------
#>  Public hospital |      323    274.57
#> Private hospital |       68    116.43
#> -------------------------------------
#>            Total |      391    391.00
#> -------------------------------------
#> chi2(1) = 28.77
#> Pr>chi2 = 0.0000
```

Observed deaths in public hospitals (323) exceed those expected if the
two groups had the same survival (about 275), and the reverse holds in
private hospitals. The test statistic is large and the p-value near
zero, so the curves differ more than chance would explain.

## Cox regression

The curves compare two groups but cannot adjust for other variables. Cox
regression estimates a **hazard ratio**: the relative rate of dying at
any moment, assuming it is constant over time. First the crude ratio,
then adjusted:

``` r

stcox(surv, hospital)
#> Cox regression with Breslow method for ties
#> Number of obs = 1064
#> LR chi2(1) = 31.88
#> Prob > chi2 = 0.0000
#> Log likelihood = -2583.812
#> --------------------------------------------------------------------------
#>                     Term | Haz. ratio   Std. err.      z  P>|.|    [95% CI
#> --------------------------------------------------------------------------
#> hospitalPrivate hospital |  0.4956896  0.06619641  -5.26  0.000  0.3815372
#> --------------------------------------------------------------------------
#> ------------------------------------
#>                     Term |         ]
#> ------------------------------------
#> hospitalPrivate hospital | 0.6439953
#> ------------------------------------
#> Subjects = 1064, failures = 391, time at risk = 5099.504
cox <- stcox(surv, hospital, stage, ses, agegr)
cox
#> Cox regression with Breslow method for ties
#> Number of obs = 1064
#> LR chi2(10) = 364.76
#> Prob > chi2 = 0.0000
#> Log likelihood = -2417.374
#> --------------------------------------------------------------------------
#>                     Term | Haz. ratio   Std. err.      z  P>|.|    [95% CI
#> --------------------------------------------------------------------------
#> hospitalPrivate hospital |  0.6554048  0.09319914  -2.97  0.003  0.4959844
#>             stageStage 2 |   2.155756    0.266233   6.22  0.000     1.6923
#>             stageStage 3 |   11.25456    1.759009  15.49  0.000   8.284981
#>             stageStage 4 |   3.944155   0.7503072   7.21  0.000   2.716613
#>           sesHigh-middle |  0.9100276   0.1206966  -0.71  0.477  0.7017138
#>           sesPoor-middle |    1.03482   0.1840908   0.19  0.847  0.7301952
#>                  sesPoor |  0.6377757  0.09176299  -3.13  0.002  0.4810579
#>               agegr40-49 |   1.293658     0.21223   1.57  0.117  0.9379424
#>               agegr50-59 |   1.635949   0.2685608   3.00  0.003   1.185864
#>                 agegr60+ |   4.398567   0.6974173   9.34  0.000   3.223654
#> --------------------------------------------------------------------------
#> ------------------------------------
#>                     Term |         ]
#> ------------------------------------
#> hospitalPrivate hospital | 0.8660665
#>             stageStage 2 |  2.746135
#>             stageStage 3 |  15.28851
#>             stageStage 4 |  5.726383
#>           sesHigh-middle |  1.180182
#>           sesPoor-middle |  1.466528
#>                  sesPoor | 0.8455487
#>               agegr40-49 |  1.784278
#>               agegr50-59 |  2.256861
#>                 agegr60+ |  6.001696
#> ------------------------------------
#> Subjects = 1064, failures = 391, time at risk = 5099.504
```

**How to read this.** Private-hospital patients had 0.5 times the hazard
of death of public-hospital patients, crude. After adjusting for stage,
socio-economic level and age, the ratio rises to 0.66 (95% CI about 0.50
to 0.87): the hospital effect is smaller than the crude one, because
private hospitals saw patients with milder disease. Stage and age have
strong effects: a hazard ratio around 11 for stage 3 against stage 1 and
around 4.4 for age 60 and over against under 40.

Two results deserve a second look. Stage 3 has a much larger hazard
ratio (11.3) than stage 4 (3.9), though stage 4 should be the more
advanced. Only 81 patients were stage 3, and just 3 of them were in
private hospitals, so the estimate is unstable and the staging may not
be strictly ordered. The “poor” socio-economic group appears to have
lower hazard (about 0.64) than the rich, which is unlikely to be a real
benefit of poverty; it more likely reflects who gets diagnosed or
referred, or how deaths were recorded.

## Checking proportional hazards

The model assumes each hazard ratio stays constant over follow-up.
[`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md)
tests this using scaled Schoenfeld residuals:

``` r

estat_phtest(cox, detail = TRUE)
#> Test of proportional-hazards assumption
#> Time function: analysis time
#> ---------------------------------------------------------
#>                          |      rho   chi2  df  Prob>chi2
#> ---------------------------------------------------------
#> hospitalPrivate hospital |  0.04866   1.00   1     0.3176
#> stageStage 2             |  0.06269   1.56   1     0.2111
#> stageStage 3             | -0.06967   1.89   1     0.1688
#> stageStage 4             | -0.09324   3.57   1     0.0587
#> sesHigh-middle           |  0.00010   0.00   1     0.9985
#> sesPoor-middle           | -0.02281   0.21   1     0.6504
#> sesPoor                  |  0.10680   4.69   1     0.0303
#> agegr40-49               | -0.06981   1.89   1     0.1691
#> agegr50-59               | -0.07213   1.95   1     0.1630
#> agegr60+                 | -0.07877   2.37   1     0.1234
#> ---------------------------------------------------------
#> Global test              |           19.45  10     0.0349
#> ---------------------------------------------------------
```

**Reading the test.** Each row tests one coefficient; a small p-value
means its effect changes over time. The global test has p about 0.03, so
there is some evidence against the assumption. The signal comes mainly
from the “poor” socio-economic group (p 0.03) and stage 4 (p 0.06),
while the hospital term (p 0.32) looks fine. With ten tests, one or two
small p-values are expected by chance, so this is a mild warning, not
proof of failure.

When a variable fails the check, one remedy is to **stratify** on it:
each stage gets its own baseline hazard, and no coefficient is estimated
for stage:

``` r

stcox(surv, hospital, ses, agegr, strata = stage)
#> Cox regression with Breslow method for ties
#> Number of obs = 1064
#> LR chi2(7) = 124.73
#> Prob > chi2 = 0.0000
#> Log likelihood = -1948.486
#> --------------------------------------------------------------------------
#>                     Term | Haz. ratio   Std. err.      z  P>|.|    [95% CI
#> --------------------------------------------------------------------------
#> hospitalPrivate hospital |  0.6669088  0.09422753  -2.87  0.004   0.505592
#>           sesHigh-middle |  0.8977172   0.1192866  -0.81  0.417  0.6918849
#>           sesPoor-middle |   1.038073   0.1853839   0.21  0.834  0.7315034
#>                  sesPoor |  0.6566738  0.09427796  -2.93  0.003  0.4956141
#>               agegr40-49 |   1.288808   0.2115739   1.55  0.122  0.9342282
#>               agegr50-59 |   1.601171   0.2635773   2.86  0.004   1.159623
#>                 agegr60+ |   4.269234   0.6778727   9.14  0.000   3.127486
#> --------------------------------------------------------------------------
#> ------------------------------------
#>                     Term |         ]
#> ------------------------------------
#> hospitalPrivate hospital | 0.8796961
#>           sesHigh-middle |  1.164784
#>           sesPoor-middle |  1.473124
#>                  sesPoor | 0.8700732
#>               agegr40-49 |  1.777967
#>               agegr50-59 |  2.210846
#>                 agegr60+ |  5.827798
#> ------------------------------------
#> Subjects = 1064, failures = 391, time at risk = 5099.504
```

The hospital hazard ratio is almost unchanged (about 0.67), which
supports the main result.

## Caveats and what to do

- **Confounding by indication.** Patients were not assigned to
  hospitals. Stage, age and income differ between hospitals and affect
  survival. Adjust for what is measured, and say what is not (for
  example comorbidity or treatment).
- **Proportional hazards.** If the global test and plots show effects
  changing over time, stratify, split follow-up into periods
  ([`stsplit()`](https://myominnoo.github.io/mStats/reference/stset.md)),
  or report hazard ratios for early and late follow-up separately.
- **Censoring must be uninformative.** Patients lost to follow-up are
  assumed to have the same risk as those who stay. If sicker patients
  drop out, curves look too good. Report how many were censored and why.
- **Time zero matters.** If patients enter the study at different points
  in their illness, survival is measured from different starting points.
  Here the entry is assumed to be diagnosis; check that it was.
- **Few events limit the model.** A common rule is about ten deaths per
  coefficient. Here 391 deaths support the ten coefficients, but the
  stage 3 group is tiny. Merge sparse categories.
- **Hazard ratios are not risk ratios.** They compare instantaneous
  rates, so say “the rate of dying” not “the risk of dying” and show
  survival curves alongside.

## Quick reference

| Task                       | mStats                                     |
|----------------------------|--------------------------------------------|
| Declare survival data      | `stset(data, time, failure = event)`       |
| Summary by group           | `stsum(surv, by = group)`                  |
| Survival at chosen times   | `sts_list(surv, by = group, at = c(1, 5))` |
| Kaplan-Meier plot          | `sts_graph(surv, by = group)`              |
| Log-rank test              | `sts_test(surv, group)`                    |
| Cox regression             | `stcox(surv, x1, x2)`                      |
| Check proportional hazards | `estat_phtest(fit, detail = TRUE)`         |
| Stratified Cox             | `stcox(surv, x1, strata = z)`              |

Next: [Stratified and curvilinear linear
regression](https://myominnoo.github.io/mStats/articles/epi-linear-regression.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

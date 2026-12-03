# Matched case-control studies

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

In a matched case-control study each case is paired with one or more
controls chosen to resemble the case on factors such as age and sex. The
matching must be respected in the analysis. This lesson analyses matched
pairs with
[`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md), then
matched sets with several controls using conditional logistic
regression, and shows what is lost if the matching is ignored. It
follows chapter 16 of Chongsuvivatwong’s [*Analysis of Epidemiological
Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

epiDisplay’s `VC1to6` and `VC1to1` hold the same small study of
oesophageal cancer in southern Thailand: 26 cases, each matched to one
to six controls (`matset` numbers the matched set). Three exposures are
recorded as 0/1: `smoking`, `alcohol` and `rubber` (ever worked in the
rubber industry). `VC1to6` has all 119 people; `VC1to1` keeps one
control per case (52 people). The study is small, so intervals are wide.
Load the data with `data(..., package = )` and do not attach epiDisplay,
which would hide mStats commands.

``` r

library(mStats)
library(dplyr)

data(VC1to1, package = "epiDisplay")
data(VC1to6, package = "epiDisplay")
```

## One control per case: `mcc()`

With 1:1 matching, only pairs that disagree on the exposure carry
information.
[`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md) takes
one row per pair, so first put each pair on a single row:

``` r

pairs <- VC1to1 |>
  group_by(matset) |>
  summarise(alcohol_case = alcohol[case == 1],
            alcohol_control = alcohol[case == 0])

mcc(pairs, alcohol_case, alcohol_control)
#> Matched pairs
#> --------------------------------------------
#> Cases \ Controls | Exposed  Unexposed  Total
#> --------------------------------------------
#>          Exposed |       8          9     17
#>        Unexposed |       2          7      9
#>            Total |      10         16     26
#> --------------------------------------------
#> -----------------------------------------------------
#>    Measure |  Estimate     [95% CI          ]  Method
#> -----------------------------------------------------
#> difference | 0.2692308  0.00317448  0.5352871        
#>      ratio |       1.7    1.032585   2.798801        
#> rel. diff. |    0.4375   0.1327907  0.7422093        
#> odds ratio |       4.5   0.9314123   42.79972   exact
#> -----------------------------------------------------
#> McNemar's chi2(1) = 4.45  Prob > chi2 = 0.0348
#> Exact McNemar significance probability = 0.0654
#> Proportion with factor: cases 0.6538462, controls 0.3846154
```

**How to read this.** The top table counts pairs by whether the case and
the control drank. The pairs where both or neither drank (the diagonal)
give no information about the exposure’s effect. The matched odds ratio
is the ratio of the two off-diagonal counts, here 4.5: in pairs that
disagree, the case was the drinker 4.5 times as often as the control.
The exact interval is wide (it includes 1), and McNemar’s test is
borderline. With only 26 pairs, the estimate is imprecise.

## Several controls per case: conditional logistic regression

With more than one control, or with several exposures at once, use
[`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md).
It conditions on each matched set, so differences between sets
(including the matching factors) drop out. `group` names the matched
set:

``` r

fit <- clogit_reg(VC1to6, case ~ smoking + rubber + alcohol,
                  group = matset, or = TRUE)
fit
#> Conditional (fixed-effects) logistic regression
#> Number of obs = 119
#> LR chi2(3) = 12.00
#> Prob > chi2 = 0.0074
#> Log likelihood = -31.89398
#> Pseudo R2 = 0.1584
#> ------------------------------------------------------------------
#>    Term | Odds ratio  Std. err.      z  P>|.|    [95% CI         ]
#> ------------------------------------------------------------------
#> smoking |   1.552337   1.003106   0.68  0.496   0.437469  5.508391
#>  rubber |  0.6330501  0.4098096  -0.71  0.480  0.1779945  2.251488
#> alcohol |   5.295084   3.151778   2.80  0.005   1.648977  17.00322
#> ------------------------------------------------------------------
```

**How to read this.** Each row is an odds ratio adjusted for the other
two exposures. Alcohol has an odds ratio of about 5 with an interval
from about 1.6 to 17, so heavy uncertainty but little support for no
effect. Smoking and rubber work have intervals that include 1. The test
at the top compares the model with one that has no exposures.

To check the numbers, the survival package fits the same model:

``` r

library(survival)
summary(clogit(case ~ smoking + rubber + alcohol + strata(matset),
               data = VC1to6))$coefficients
#>               coef exp(coef)  se(coef)          z    Pr(>|z|)
#> smoking  0.4397615 1.5523369 0.6461910  0.6805442 0.496159971
#> rubber  -0.4572057 0.6330501 0.6473574 -0.7062648 0.480023464
#> alcohol  1.6667789 5.2950842 0.5952271  2.8002403 0.005106458
```

The coefficients and standard errors agree with the mStats output.

## What matching changes

Ordinary logistic regression ignores the sets and treats all 119 people
as unrelated:

``` r

logistic(VC1to6, case ~ smoking + rubber + alcohol)
#> Logistic regression
#> Number of obs = 119
#> LR chi2(3) = 8.91
#> Prob > chi2 = 0.0305
#> Log likelihood = -58.01776
#> Pseudo R2 = 0.0713
#> ------------------------------------------------------------------------
#>        Term | Odds ratio   Std. err.      z  P>|.|    [95% CI          ]
#> ------------------------------------------------------------------------
#> (Intercept) |   0.139367  0.07229179  -3.80  0.000   0.050423  0.3852043
#>     smoking |   1.481566   0.8777781   0.66  0.507  0.4638876   4.731832
#>      rubber |  0.5845053   0.2910938  -1.08  0.281  0.2202294   1.551321
#>     alcohol |   3.232949     1.60697   2.36  0.018   1.220396   8.564403
#> ------------------------------------------------------------------------
#> Note: _cons (Intercept) estimates baseline odds.
```

The estimate for alcohol is smaller (about 3.2 against 5.3) than the
conditional one. Ignoring matching pulls ratios towards 1 when the
matching factors are related to exposure, which is what matching is
meant to control. The unmatched model also adds an intercept that has no
meaning here.

## Caveats and what to do

- **Small sample.** There are 26 cases, so intervals are wide and
  estimates depend on a few pairs. Report intervals, not only p-values,
  and avoid adjusting for many variables (a common rule is about ten
  cases per variable). If the model will not fit or an interval is
  absurdly large, drop the variable or use exact methods.
- **Matching variables cannot be studied.** Anything used for matching
  is controlled by design and has no estimate. If its effect matters,
  match on fewer factors or use an unmatched design with adjustment.
- **Overmatching.** Matching on something affected by the exposure, or
  too closely related to it, hides a real effect. Match only on factors
  that predict the outcome and are not on the causal path.
- **Only informative sets count.** Sets where every member has the same
  exposure contribute nothing. The effective sample can be much smaller
  than the number of people.
- **Recall and selection bias.** Exposure here is self-reported after
  diagnosis, and controls may not represent the source population.
  Matching does not fix either.

## Quick reference

| Task | mStats |
|----|----|
| 1:1 pairs, McNemar and matched odds ratio | `mcc(pairs, case_exposed, control_exposed)` |
| Matched sets, one or several exposures | `clogit_reg(data, y ~ x1 + x2, group = set, or = TRUE)` |
| Compare with an unmatched analysis | `logistic(data, y ~ x1 + x2)` |
| Cross-check | `survival::clogit(y ~ x + strata(set))` |

Next: [Case-control study with a risk
factor](https://myominnoo.github.io/mStats/articles/epi-case-control-logistic.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

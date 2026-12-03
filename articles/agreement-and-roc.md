# Agreement and diagnostic accuracy

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Agreement and diagnostic accuracy answer different questions. Agreement
asks whether two raters give comparable classifications. Accuracy asks
whether a measurement separates people with and without a condition.
This vignette uses two small public datasets: anxiety ratings from the
irr package and a biomarker study from the pROC package.

``` r

library(mStats)
library(dplyr)
```

## About the data and the methods

> **Data.** [`irr::anxiety`](https://rdrr.io/pkg/irr/man/anxiety.html):
> three raters scored the anxiety of 20 people on a six-point scale.
> [`pROC::aSAH`](https://rdrr.io/pkg/pROC/man/aSAH.html): 113 patients
> after subarachnoid haemorrhage, 41 with a poor outcome after six
> months, with two admission biomarkers (S100B and NDKA).
>
> **Methods.** Cohen’s kappa measures agreement beyond chance; ROC
> analysis measures how well a continuous score separates people with
> and without an outcome (area under the curve, 0.5 is chance and 1 is
> perfect);
> [`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md)
> compares areas from the same people.

## Agreement beyond chance

In the `anxiety` data of the irr package, three raters scored the
anxiety of 20 people on a six-point scale. Some agreement would occur by
chance alone, so look at two of the raters:

``` r

anxiety <- new.env()
data(anxiety, package = "irr", envir = anxiety)
ratings <- anxiety$anxiety

kap(ratings, rater1, rater2)
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    30.00%              20.50%  0.1195     0.1027  1.16  0.1223
```

[`kap()`](https://myominnoo.github.io/mStats/reference/kap.md) reports
observed agreement, the agreement expected from each rater’s category
frequencies, and Cohen’s kappa. Here the raters agree on 30% of the
people, where chance alone would give 20.5%, so kappa is small (0.12).

For an ordered scale, nearby disagreements can count less heavily than
distant ones:

``` r

kap(ratings, rater1, rater2, wgt = "w")
#> Ratings weighted by:
#> 1.0000 0.8000 0.6000 0.4000 0.2000 0.0000
#> 0.8000 1.0000 0.8000 0.6000 0.4000 0.2000
#> 0.6000 0.8000 1.0000 0.8000 0.6000 0.4000
#> 0.4000 0.6000 0.8000 1.0000 0.8000 0.6000
#> 0.2000 0.4000 0.6000 0.8000 1.0000 0.8000
#> 0.0000 0.2000 0.4000 0.6000 0.8000 1.0000
#> 
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    76.00%              70.40%  0.1892     0.1336  1.42  0.0784
```

The weighted kappa is higher (0.19) because most disagreements are by
only one or two points. The weighted result is not automatically
preferable. Choose weights before looking at the data, and only when the
scale’s spacing makes that meaningful.

## Accuracy of a continuous score

The `aSAH` data of the pROC package follow 113 patients after a
subarachnoid haemorrhage. The outcome after six months is good or poor,
and two blood biomarkers, S100B and NDKA, were measured on admission.
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) makes
the event explicit as 0 and 1: a higher score should mean more evidence
for it.

``` r

scores <- pROC::aSAH |>
  transmute(poor = as.integer(outcome == "Poor"), s100b, ndka)

roctab(scores, poor, s100b, detail = TRUE)
#> Detailed report of sensitivity and specificity
#> -----------------------------------------------------------------------------
#> Cutpoint    | Sensitivity  Specificity  Correctly classified      LR+     LR-
#> -----------------------------------------------------------------------------
#> ( >= 0.03 ) |     100.00%        0.00%                36.28%   1.0000        
#> ( >= 0.04 ) |      97.56%        0.00%                35.40%   0.9756        
#> ( >= 0.05 ) |      97.56%        6.94%                39.82%   1.0484  0.3512
#> ( >= 0.06 ) |      97.56%       11.11%                42.48%   1.0976  0.2195
#> ( >= 0.07 ) |      97.56%       13.89%                44.25%   1.1330  0.1756
#> ( >= 0.08 ) |      90.24%       22.22%                46.90%   1.1603  0.4390
#> ( >= 0.09 ) |      87.80%       30.56%                51.33%   1.2644  0.3991
#> ( >= 0.1 )  |      82.93%       38.89%                54.87%   1.3570  0.4390
#> ( >= 0.11 ) |      78.05%       48.61%                59.29%   1.5188  0.4516
#> ( >= 0.12 ) |      75.61%       54.17%                61.95%   1.6497  0.4503
#> ( >= 0.13 ) |      73.17%       54.17%                61.06%   1.5965  0.4953
#> ( >= 0.14 ) |      68.29%       58.33%                61.95%   1.6390  0.5436
#> ( >= 0.15 ) |      65.85%       63.89%                64.60%   1.8236  0.5345
#> ( >= 0.16 ) |      65.85%       69.44%                68.14%   2.1552  0.4917
#> ( >= 0.17 ) |      63.41%       73.61%                69.91%   2.4031  0.4970
#> ( >= 0.18 ) |      63.41%       76.39%                71.68%   2.6858  0.4789
#> ( >= 0.19 ) |      63.41%       77.78%                72.57%   2.8537  0.4704
#> ( >= 0.22 ) |      63.41%       80.56%                74.34%   3.2613  0.4542
#> ( >= 0.23 ) |      60.98%       80.56%                73.45%   3.1359  0.4844
#> ( >= 0.24 ) |      58.54%       80.56%                72.57%   3.0105  0.5147
#> ( >= 0.25 ) |      58.54%       81.94%                73.45%   3.2420  0.5060
#> ( >= 0.26 ) |      56.10%       81.94%                72.57%   3.1069  0.5358
#> ( >= 0.27 ) |      53.66%       81.94%                71.68%   2.9719  0.5655
#> ( >= 0.28 ) |      51.22%       81.94%                70.80%   2.8368  0.5953
#> ( >= 0.3 )  |      51.22%       83.33%                71.68%   3.0732  0.5854
#> ( >= 0.32 ) |      48.78%       83.33%                70.80%   2.9268  0.6146
#> ( >= 0.33 ) |      46.34%       84.72%                70.80%   3.0333  0.6333
#> ( >= 0.34 ) |      43.90%       86.11%                70.80%   3.1610  0.6515
#> ( >= 0.35 ) |      43.90%       87.50%                71.68%   3.5122  0.6411
#> ( >= 0.38 ) |      41.46%       87.50%                70.80%   3.3171  0.6690
#> ( >= 0.41 ) |      41.46%       88.89%                71.68%   3.7317  0.6585
#> ( >= 0.43 ) |      39.02%       88.89%                70.80%   3.5122  0.6860
#> ( >= 0.44 ) |      39.02%       90.28%                71.68%   4.0139  0.6754
#> ( >= 0.45 ) |      34.15%       90.28%                69.91%   3.5122  0.7295
#> ( >= 0.46 ) |      34.15%       91.67%                70.80%   4.0976  0.7184
#> ( >= 0.47 ) |      34.15%       93.06%                71.68%   4.9171  0.7077
#> ( >= 0.48 ) |      34.15%       95.83%                73.45%   8.1951  0.6872
#> ( >= 0.49 ) |      31.71%       97.22%                73.45%  11.4146  0.7024
#> ( >= 0.5 )  |      29.27%       97.22%                72.57%  10.5366  0.7275
#> ( >= 0.52 ) |      29.27%      100.00%                74.34%           0.7073
#> ( >= 0.56 ) |      26.83%      100.00%                73.45%           0.7317
#> ( >= 0.58 ) |      24.39%      100.00%                72.57%           0.7561
#> ( >= 0.7 )  |      21.95%      100.00%                71.68%           0.7805
#> ( >= 0.71 ) |      19.51%      100.00%                70.80%           0.8049
#> ( >= 0.74 ) |      14.63%      100.00%                69.03%           0.8537
#> ( >= 0.77 ) |      12.20%      100.00%                68.14%           0.8780
#> ( >= 0.82 ) |       9.76%      100.00%                67.26%           0.9024
#> ( >= 0.86 ) |       7.32%      100.00%                66.37%           0.9268
#> ( >= 0.96 ) |       4.88%      100.00%                65.49%           0.9512
#> ( >= 2.07 ) |       2.44%      100.00%                64.60%           0.9756
#> ( > 2.07 )  |       0.00%      100.00%                63.72%           1.0000
#> -----------------------------------------------------------------------------
#> 
#> --------------------------------------------------
#>  | Obs  ROC area  Std. err.  [95% conf.  interval]
#> --------------------------------------------------
#>  | 113    0.7314     0.0517     0.63012    0.83262
#> --------------------------------------------------
```

The ROC area is the probability that a randomly chosen patient with a
poor outcome has a higher score than a randomly chosen patient with a
good one, with ties split evenly. For S100B it is 0.73. The detailed
table is useful for selecting a threshold, but it does not select one
for you: false positive and false negative consequences belong to the
clinical context.

## Comparing scores on the same people

[`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md) uses
the paired nature of the data when comparing two ROC areas; analysing
each score separately would discard that information.

``` r

roccomp(scores, poor, s100b, ndka)
#> -------------------------------------------------------
#>       | Obs  ROC area  Std. err.  [95% conf.  interval]
#> -------------------------------------------------------
#> s100b | 113    0.7314     0.0517     0.63012    0.83262
#> ndka  | 113    0.6120     0.0565     0.50124    0.72267
#> -------------------------------------------------------
#> H0: area(s100b) = area(ndka)
#> chi2(1) = 1.93   Prob>chi2 = 0.1643
```

S100B (0.73) has the larger area, but with 113 patients the difference
from NDKA (0.61) is not statistically convincing (p = 0.16).

## How to read these results, and caveats

- **Kappa.** Raters agree on 30% of people against 20.5% expected by
  chance, kappa 0.12 (p = 0.12): agreement is not distinguishable from
  chance with only 20 people. Weighted kappa (0.19) gives credit for
  near misses and is still low.
- **Kappa depends on prevalence and the number of categories.** The same
  level of agreement can give different kappas in different groups;
  always show the raw agreement too.
- **ROC area.** S100B has an area of 0.73 (95% CI 0.63 to 0.83): a
  randomly chosen poor-outcome patient has a higher S100B than a
  good-outcome one 73% of the time. This is fair, not strong.
- **Comparing markers.** NDKA scores 0.61. The difference from S100B is
  not significant (p = 0.16), but the study is small, so it does not
  show the two markers are equal either.
- **Thresholds.** The detailed table shows the trade-off between
  sensitivity and specificity; picking the cutpoint that fits this
  table’s data alone overfits. Validate it in another sample.
- **Caveats.** Biomarkers were measured on admission, so the ROC says
  nothing about whether acting on them improves care. Predictive values
  depend on prevalence in the setting.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata                       | R with mStats                           |
|-----------------------------|-----------------------------------------|
| `kap rater1 rater2, wgt(w)` | `kap(d, rater1, rater2, wgt = "w")`     |
| `roctab poor s100b, detail` | `roctab(d, poor, s100b, detail = TRUE)` |
| `roccomp poor s100b ndka`   | `roccomp(d, poor, s100b, ndka)`         |

------------------------------------------------------------------------

Next: [Competing
risks](https://myominnoo.github.io/mStats/articles/competing-risks.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

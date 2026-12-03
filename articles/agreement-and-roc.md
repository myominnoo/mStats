# Agreement and diagnostic accuracy

Agreement and diagnostic accuracy answer different questions. Agreement
asks whether two raters give comparable classifications. Accuracy asks
whether a measurement separates people with and without a condition.
This vignette uses small reproducible datasets so that the calculations
remain visible.

``` r

library(mStats)
library(dplyr)
```

## Agreement beyond chance

Two clinicians classify eight images on an ordered three-level scale.
The ratings agree often, but some agreement would occur simply because
both clinicians use the middle category often.

``` r

ratings <- tibble(
  clinician_a = c(1, 2, 2, 3, 3, 3, 1, 2),
  clinician_b = c(1, 2, 3, 3, 2, 3, 1, 1)
)

kap(ratings, clinician_a, clinician_b, tab = TRUE)
#> ----------------------------
#> clinician_a | 1  2  3  Total
#> ----------------------------
#> 1           | 2  0  0      2
#> 2           | 1  1  1      3
#> 3           | 0  1  2      3
#> Total       | 3  2  3      8
#> ----------------------------
#> 
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    62.50%              32.81%  0.4419     0.2429  1.82  0.0345
```

[`kap()`](https://myominnoo.github.io/mStats/reference/kap.md) reports
observed agreement, the agreement expected from each rater’s category
frequencies, and Cohen’s kappa. For an ordered scale, nearby
disagreements can count less heavily than distant ones:

``` r

kap(ratings, clinician_a, clinician_b, wgt = "w")
#> Ratings weighted by:
#> 1.0000 0.5000 0.0000
#> 0.5000 1.0000 0.5000
#> 0.0000 0.5000 1.0000
#> 
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    81.25%              54.69%  0.5862     0.2761  2.12  0.0169
```

The weighted result is not automatically preferable. Choose weights
before looking at the data, and only when the scale’s spacing makes that
meaningful.

## Accuracy of a continuous score

Here `am` is the known binary outcome and a lower vehicle weight is used
as a toy diagnostic score.
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) makes
the direction explicit: a higher score should mean more evidence for the
event.

``` r

scores <- mtcars |>
  transmute(disease = am, score = -wt, quarter_mile = qsec)

roctab(scores, disease, score, detail = TRUE)
#> Detailed report of sensitivity and specificity
#> -------------------------------------------------------------------------------
#> Cutpoint      | Sensitivity  Specificity  Correctly classified      LR+     LR-
#> -------------------------------------------------------------------------------
#> ( >= -5.424 ) |     100.00%        0.00%                40.62%   1.0000        
#> ( >= -5.345 ) |     100.00%        5.26%                43.75%   1.0556  0.0000
#> ( >= -5.25 )  |     100.00%       10.53%                46.88%   1.1176  0.0000
#> ( >= -4.07 )  |     100.00%       15.79%                50.00%   1.1875  0.0000
#> ( >= -3.845 ) |     100.00%       21.05%                53.12%   1.2667  0.0000
#> ( >= -3.84 )  |     100.00%       26.32%                56.25%   1.3571  0.0000
#> ( >= -3.78 )  |     100.00%       31.58%                59.38%   1.4615  0.0000
#> ( >= -3.73 )  |     100.00%       36.84%                62.50%   1.5833  0.0000
#> ( >= -3.57 )  |     100.00%       42.11%                65.62%   1.7273  0.0000
#> ( >= -3.52 )  |      92.31%       47.37%                65.62%   1.7538  0.1624
#> ( >= -3.46 )  |      92.31%       52.63%                68.75%   1.9487  0.1462
#> ( >= -3.44 )  |      92.31%       57.89%                71.88%   2.1923  0.1329
#> ( >= -3.435 ) |      92.31%       73.68%                81.25%   3.5077  0.1044
#> ( >= -3.215 ) |      92.31%       78.95%                84.38%   4.3846  0.0974
#> ( >= -3.19 )  |      92.31%       84.21%                87.50%   5.8462  0.0913
#> ( >= -3.17 )  |      92.31%       89.47%                90.62%   8.7692  0.0860
#> ( >= -3.15 )  |      84.62%       89.47%                87.50%   8.0385  0.1719
#> ( >= -2.875 ) |      84.62%       94.74%                90.62%  16.0769  0.1624
#> ( >= -2.78 )  |      76.92%       94.74%                87.50%  14.6154  0.2436
#> ( >= -2.77 )  |      69.23%       94.74%                84.38%  13.1538  0.3248
#> ( >= -2.62 )  |      61.54%       94.74%                81.25%  11.6923  0.4060
#> ( >= -2.465 ) |      53.85%       94.74%                78.12%  10.2308  0.4872
#> ( >= -2.32 )  |      53.85%      100.00%                81.25%           0.4615
#> ( >= -2.2 )   |      46.15%      100.00%                78.12%           0.5385
#> ( >= -2.14 )  |      38.46%      100.00%                75.00%           0.6154
#> ( >= -1.935 ) |      30.77%      100.00%                71.88%           0.6923
#> ( >= -1.835 ) |      23.08%      100.00%                68.75%           0.7692
#> ( >= -1.615 ) |      15.38%      100.00%                65.62%           0.8462
#> ( >= -1.513 ) |       7.69%      100.00%                62.50%           0.9231
#> ( > -1.513 )  |       0.00%      100.00%                59.38%           1.0000
#> -------------------------------------------------------------------------------
#> 
#> --------------------------------------------------
#>  | Obs  ROC area  Std. err.  [95% conf.  interval]
#> --------------------------------------------------
#>  |  32    0.9332     0.0481     0.83890    1.02750
#> --------------------------------------------------
```

The ROC area is the probability that a randomly chosen case has a higher
score than a randomly chosen noncase, with ties split evenly. The
detailed table is useful for selecting a threshold, but it does not
select one for you: false positive and false negative consequences
belong to the scientific context.

## Comparing scores on the same people

[`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md) uses
the paired nature of the data when comparing two ROC areas; analysing
each score separately would discard that information.

``` r

roccomp(scores, disease, score, quarter_mile)
#> --------------------------------------------------------------
#>              | Obs  ROC area  Std. err.  [95% conf.  interval]
#> --------------------------------------------------------------
#> score        |  32    0.9332     0.0481     0.83890    1.02750
#> quarter_mile |  32    0.3806     0.1100     0.16500    0.59613
#> --------------------------------------------------------------
#> H0: area(score) = area(quarter_mile)
#> chi2(1) = 32.88   Prob>chi2 = 0.0000
```

## Quick reference

| Stata | R with mStats |
|----|----|
| `kap rater_a rater_b, wgt(w)` | `kap(d, rater_a, rater_b, wgt = "w")` |
| `roctab disease score, detail` | `roctab(d, disease, score, detail = TRUE)` |
| `roccomp disease score_a score_b` | `roccomp(d, disease, score_a, score_b)` |

# Paired and repeated measurements

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

When the same people are measured twice, the two measurements are not
independent, and the analysis must use that. This lesson, inspired by
the paired-data material in Alan C. Acock’s *A Gentle Introduction to
Stata* (4th ed.), uses original text and code. The data are R’s built-in
`sleep`: extra hours of sleep for ten patients under two drugs.

``` r

library(mStats)
library(dplyr)
library(tidyr)
```

## About the data and the methods

> **Data.** [`datasets::sleep`](https://rdrr.io/r/datasets/sleep.html):
> extra hours of sleep for ten patients, each given two drugs (the
> classic 1905 study). The same patient appears under both drugs.
>
> **Methods.** Paired t-test on the within-patient difference;
> signed-rank test when the differences are not normal; an unpaired test
> shown only for comparison.

## Long to wide

The data arrive in long form, one row per patient and drug. Paired
commands want one row per patient, so reshape first.

``` r

paired <- sleep |>
  mutate(ID = as.character(ID)) |>
  pivot_wider(names_from = group, values_from = extra, names_prefix = "drug_")

paired
#> # A tibble: 10 × 3
#>    ID    drug_1 drug_2
#>    <chr>  <dbl>  <dbl>
#>  1 1        0.7    1.9
#>  2 2       -1.6    0.8
#>  3 3       -0.2    1.1
#>  4 4       -1.2    0.1
#>  5 5       -0.1   -0.1
#>  6 6        3.4    4.4
#>  7 7        3.7    5.5
#>  8 8        0.8    1.6
#>  9 9        0      4.6
#> 10 10       2      3.4
```

## A paired t test

[`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md) with
two variables treats them as paired. It reports the mean of the
within-patient differences, which is what matters.

``` r

ttest(paired, drug_1, drug_2)
#> -------------------------------------------------------------------
#> Variable | Obs   Mean  Std. err.  Std. dev.     [95% CI           ]
#> -------------------------------------------------------------------
#>   drug_1 |  10   0.75  0.5657345    1.78901  -0.5297804     2.02978
#>   drug_2 |  10   2.33  0.6331666   2.002249   0.8976775    3.762322
#>     diff |  10  -1.58  0.3889587   1.229995   -2.459886  -0.7001142
#> -------------------------------------------------------------------
#> H0: mean(diff) = 0
#> t = -4.0621   Degrees of freedom = 9
#> Pr(T < t) = 0.0014
#> Pr(|T| > |t|) = 0.0028
#> Pr(T > t) = 0.9986
```

Using an unpaired test on the same numbers would throw away the pairing
and usually lose power. Compare it to see the difference.

``` r

ttest(paired, drug_1, drug_2, unpaired = TRUE)
#> ----------------------------------------------------------------
#> Variable | Obs  Mean  Std. err.  Std. dev.     [95% CI         ]
#> ----------------------------------------------------------------
#>   drug_1 |  10  0.75  0.5657345    1.78901  -0.5297804   2.02978
#>   drug_2 |  10  2.33  0.6331666   2.002249   0.8976775  3.762322
#> Combined |  20  1.54  0.4512206    2.01792   0.5955845  2.484416
#>     diff |                                   -3.363874  0.203874
#> ----------------------------------------------------------------
#> H0: diff = 0
#> t = -1.8608   Degrees of freedom = 18
#> Pr(T < t) = 0.0396
#> Pr(|T| > |t|) = 0.0792
#> Pr(T > t) = 0.9604
```

## When the differences are not normal

The signed-rank test uses only the ordering of the differences.

``` r

signrank(paired, drug_1, drug_2)
#> ----------------------------------
#>     Sign | Obs  Rank sum  Expected
#> ----------------------------------
#> Positive |   0         0        27
#> Negative |   9        54        27
#>     Zero |   1         1         1
#>      All |  10        55        55
#> ----------------------------------
#> Unadjusted variance   96.25
#> Adjustment for ties   -0.12
#> Adjustment for zeros  -0.25
#> Adjusted variance     95.88
#> z = -2.757
#> Prob > |z| = 0.0058
#> Exact prob = 0.0039
```

## More than two time points

Repeated-measures ANOVA is not yet part of mStats. Two practical routes
are still available: compare each pair of occasions with the paired
tests above (adjusting the p-values for the number of comparisons), or
model the repeated measures with a mixed model from another package.

## How to read these results, and caveats

- **Pairing matters.** Drug 2 gave 1.58 more hours of sleep (95% CI 0.70
  to 2.46, p = 0.003, paired). The unpaired test on the same numbers
  gives p = 0.079, because it ignores that the same people were measured
  twice.
- **Signed-rank test** (exact p = 0.004) agrees, and does not need
  normal differences. One patient had no difference and drops out of the
  ranking.
- **n = 10.** The confidence interval is wide, so the true effect could
  be small or large. Normality of the differences cannot be checked well
  with ten values.
- **Design issues.** If drug order was not randomised, an order effect
  can look like a drug effect. The data give no information on order.
- **More than two occasions** need repeated-measures ANOVA or a mixed
  model, which mStats does not provide.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

------------------------------------------------------------------------

Next: [Tables for categorical
outcomes](https://myominnoo.github.io/mStats/articles/categorical-outcome-tables.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

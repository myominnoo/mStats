# Meta-analysis of continuous outcomes

> AI check · passed 3 Dec 2026 Human review · pending

This lesson calculates and combines mean differences and standardized
mean differences from group means, standard deviations, and sample
sizes. The invented study summaries are for instruction only.

## Prepare study-level estimates

``` r

library(mStats)
#> 
#> Attaching package: 'mStats'
#> The following object is masked from 'package:utils':
#> 
#>     zip
studies <- data.frame(
  study = paste("Study", LETTERS[1:8]),
  mean_t = c(8.2, 7.9, 8.5, 7.4, 8.1, 7.7, 8.7, 7.8),
  sd_t = c(2.1, 1.9, 2.4, 2.0, 2.2, 1.8, 2.3, 2.1),
  n_t = c(42, 55, 38, 62, 49, 58, 44, 51),
  mean_c = c(7.3, 7.4, 7.8, 7.1, 7.5, 7.2, 8.0, 7.1),
  sd_c = c(2.0, 2.2, 2.1, 2.3, 2.0, 2.1, 2.4, 2.0),
  n_c = c(40, 53, 41, 60, 50, 57, 46, 48)
)
```

Mean difference (`MD`) keeps the outcome’s original units. Hedges’ g
(`SMD`) puts studies on a common standard-deviation scale and applies a
small-sample bias correction. Use a standardized effect only when
combining instruments that measure the same underlying construct.

``` r

md <- meta_esize(studies, "MD", study, n1 = n_t, mean1 = mean_t,
                 sd1 = sd_t, n0 = n_c, mean0 = mean_c, sd0 = sd_c)
smd <- meta_esize(studies, "SMD", study, n1 = n_t, mean1 = mean_t,
                  sd1 = sd_t, n0 = n_c, mean0 = mean_c, sd0 = sd_c)
head(report_table(md))
#>     study  yi       sei
#> 1 Study A 0.9 0.4527693
#> 2 Study B 0.5 0.3961781
#> 3 Study C 0.7 0.5090579
#> 4 Study D 0.3 0.3907465
#> 5 Study E 0.6 0.4228185
#> 6 Study F 0.5 0.3650075
head(report_table(smd))
#>     study        yi       sei
#> 1 Study A 0.4345016 0.2214655
#> 2 Study B 0.2418593 0.1918252
#> 3 Study C 0.3081866 0.2243235
#> 4 Study D 0.1384851 0.1801799
#> 5 Study E 0.2833174 0.2004732
#> 6 Study F 0.2541264 0.1860236
```

## Pool with a random-effects model

``` r

fit <- meta_summarize(smd, model = "random", method = "REML",
                      prediction = TRUE)
fit
#> Meta-analysis summary
#> Model: random (REML)
#> Number of studies = 8
#> Heterogeneity: tau-squared = 0; I-squared = 0%
#> Prediction interval: [0.103904, 0.4504672]
#> -----------------------------------------------------------------------
#> Effect    |  Estimate   Std. err.        [conf. interval]         P>|z|
#> -----------------------------------------------------------------------
#> Hedges' g | 0.2771856  0.07081646  [0.1383879, 0.4159833]  9.072664e-05
#> -----------------------------------------------------------------------
#> Test of homogeneity: Q(7) = 1.266697; p = 0.9893093
```

The pooled estimate is an average across the distribution of study
effects. The prediction interval is relevant when the goal includes
understanding the range of effects across settings, not just estimating
the mean.

``` r

meta_forestplot(fit)
```

![](meta-continuous_files/figure-html/forest-1.png)

## Report the result

`report_table(fit)` and `report_stats(fit)` return data frames. Format
those with `gt` or `flextable` for a manuscript, preserving the effect
scale and confidence interval in the caption or table note.

``` r

report_table(fit)
#>     measure  estimate         se statistic            p     lower     upper
#> 1 Hedges' g 0.2771856 0.07081646  3.914141 9.072664e-05 0.1383879 0.4159833
#>   prediction_lower prediction_upper
#> 1         0.103904        0.4504672
report_stats(fit)
#>   studies  model method tau2 I2 H2        Q Q_df       Q_p level
#> 1       8 random   REML    0  0  1 1.266697    7 0.9893093    95
```

## Limits to keep in view

This summary-data workflow assumes independent groups within each study
and independent study estimates. It does not correct for repeated
measurements, cluster randomization, multiple outcomes from the same
sample, or correlated contrasts. Those designs need their covariance
structure represented explicitly.

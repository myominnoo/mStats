# Meta-analysis of binary outcomes

> AI check · passed 3 Dec 2026 Human review · pending

This lesson calculates risk ratios, odds ratios, and risk differences
from two-group study summaries, pools them across studies, and prepares
a forest plot. The studies below are fictional and serve only to
demonstrate the workflow.

## Study summaries

``` r

library(mStats)
#> 
#> Attaching package: 'mStats'
#> The following object is masked from 'package:utils':
#> 
#>     zip
binary <- data.frame(
  study = paste("Trial", LETTERS[1:8]),
  event_t = c(18, 22, 15, 30, 11, 26, 19, 14),
  n_t = c(120, 160, 100, 210, 90, 180, 130, 105),
  event_c = c(27, 31, 21, 39, 18, 33, 28, 20),
  n_c = c(125, 158, 104, 205, 95, 176, 135, 110)
)
```

The first group is the intervention group and the second is the
comparator. Each row must represent an independent study. For a risk
ratio, the analysis is performed on the log scale; the pooled estimate
and intervals remain on that scale until a plot is explicitly
exponentiated.

## Choose an effect measure

``` r

rr <- meta_esize(binary, "RR", study, event_t, n_t, event_c, n_c)
report_table(rr)
#>     study         yi       sei
#> 1 Trial A -0.3646431 0.2761508
#> 2 Trial B -0.3555235 0.2552126
#> 3 Trial C -0.2972515 0.3076854
#> 4 Trial D -0.2864618 0.2221135
#> 5 Trial E -0.4384093 0.3533090
#> 6 Trial F -0.2608839 0.2398483
#> 7 Trial G -0.3500252 0.2706403
#> 8 Trial H -0.3101549 0.3206460
```

Odds ratios and risk differences use the same study summaries:

``` r

or <- meta_esize(binary, "OR", study, event_t, n_t, event_c, n_c)
rd <- meta_esize(binary, "RD", study, event_t, n_t, event_c, n_c)
head(report_table(or))
#>     study         yi       sei
#> 1 Trial A -0.4454704 0.3355601
#> 2 Trial B -0.4260113 0.3046851
#> 3 Trial C -0.3602829 0.3716162
#> 4 Trial D -0.3433333 0.2656200
#> 5 Trial E -0.5181189 0.4148613
#> 6 Trial F -0.3125190 0.2867945
head(report_table(rd))
#>     study          yi        sei
#> 1 Trial A -0.06600000 0.04916556
#> 2 Trial B -0.05870253 0.04170560
#> 3 Trial C -0.05192308 0.05314622
#> 4 Trial D -0.04738676 0.03653162
#> 5 Trial E -0.06725146 0.05299628
#> 6 Trial F -0.04305556 0.03939729
```

For RR or OR, `correction` controls the continuity correction for zero
cells. Double-zero studies are omitted because they provide no
information about a relative effect. Choose the measure and correction
before looking at the results, and report that choice.

## Pool and inspect

``` r

pooled <- meta_summarize(rr, model = "random", method = "REML",
                         prediction = TRUE)
pooled
#> Meta-analysis summary
#> Model: random (REML)
#> Number of studies = 8
#> Heterogeneity: tau-squared = 0; I-squared = 0%
#> Prediction interval: [-0.559501, -0.0887497]
#> -------------------------------------------------------------------------
#> Effect     |   Estimate   Std. err.        [conf. interval]         P>|z|
#> -------------------------------------------------------------------------
#> Risk ratio | -0.3241253  0.09619294  [-0.51266, -0.1355906]  0.0007529549
#> -------------------------------------------------------------------------
#> Test of homogeneity: Q(7) = 0.2582567; p = 0.9999398
report_table(pooled)
#>      measure   estimate         se statistic            p    lower      upper
#> 1 Risk ratio -0.3241253 0.09619294 -3.369534 0.0007529549 -0.51266 -0.1355906
#>   prediction_lower prediction_upper
#> 1        -0.559501       -0.0887497
report_stats(pooled)
#>   studies  model method tau2 I2 H2         Q Q_df       Q_p level
#> 1       8 random   REML    0  0  1 0.2582567    7 0.9999398    95
```

`tau2`, `I2`, and Cochran’s Q describe between-study variation. A
prediction interval estimates a range for an effect in a future
comparable study; it can be much wider than the confidence interval for
the mean effect.

``` r

meta_forestplot(pooled, exponentiate = TRUE)
```

![](meta-binary_files/figure-html/forest-1.png)

The x-axis is displayed as a risk ratio, while the calculations stay on
the log scale. The vertical line at one marks the null relative effect.
A forest plot summarizes the estimates; it does not explain why the
studies differ.

## Make a publication table

The returned data can be formatted with standard table packages. This
example uses `gt`; the same report accessors can feed `gtsummary`,
`flextable`, or a custom Word workflow with `officer`.

``` r

gt::gt(report_table(pooled)) |>
  gt::fmt_number(columns = c(estimate, se, lower, upper), decimals = 2) |>
  gt::tab_header(title = "Pooled risk ratio")
```

| Pooled risk ratio |  |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|
| measure | estimate | se | statistic | p | lower | upper | prediction_lower | prediction_upper |
| Risk ratio | −0.32 | 0.10 | -3.369534 | 0.0007529549 | −0.51 | −0.14 | -0.559501 | -0.0887497 |

## Limits to keep in view

The inverse-variance models assume independent study estimates and use
the standard errors supplied or calculated from the summaries. This
workflow does not handle multi-arm dependence, cluster-randomized
designs, adjusted estimates with shared covariances, or rare-event
methods. It is not a substitute for checking the original study reports
or registering an analysis protocol.

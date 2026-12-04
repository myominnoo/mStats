# Funnel plots and sensitivity to small-study effects

> AI check · passed 3 Dec 2026 Human review · pending

Funnel plots and asymmetry tests are exploratory tools for small-study
effects. A pattern can arise from selective reporting, differences in
study quality or populations, or chance. It does not diagnose
publication bias by itself. The following invented data are only an
example.

## Inspect the funnel plot

``` r

library(mStats)
#> 
#> Attaching package: 'mStats'
#> The following object is masked from 'package:utils':
#> 
#>     zip
studies <- data.frame(
  study = paste("Study", LETTERS[1:12]),
  yi = c(.05, .12, .16, .2, .23, .28, .31, .36, .44, .52, .66, .81),
  sei = c(.08, .1, .12, .14, .15, .17, .18, .19, .21, .22, .24, .27)
)
effects <- meta_set(studies, yi, sei, study, effect_label = "Effect")
fit <- meta_summarize(effects, model = "random", method = "REML")
```

``` r

meta_funnelplot(fit, contours = TRUE)
```

![](meta-publication-bias_files/figure-html/funnel-1.png)

The dotted contours show two-sided significance regions around the null
effect. They help describe the plot but do not distinguish publication
bias from other causes of asymmetry.

## Run small-study-effect tests

``` r

meta_bias(effects, test = "egger", model = "random")
#> Test for small-study effects: Egger
#> Number of studies = 12
#> Model: random (REML)
#> Slope = 3.320938; SE = 0.8091364; z = 4.104299; p = 4.055434e-05
#> Interpret cautiously: asymmetry can have causes other than publication bias, and these tests have low power.
meta_bias(effects, test = "begg")
#> Test for small-study effects: Begg
#> Number of studies = 12
#> Kendall's tau = 1; z = 4.457216; p = 8.303107e-06
#> Interpret cautiously: asymmetry can have causes other than publication bias, and these tests have low power.
```

These tests have low power with few studies and can have inflated error
rates when effects are heterogeneous or binary outcomes are used.
Interpret them alongside study design, protocols, and the funnel plot; a
non-significant test does not rule out missing evidence.

## Treat trim-and-fill as sensitivity analysis

[`meta_trimfill()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
uses the optional `metafor` package. It estimates missing studies under
one rank-based selection model and recalculates a pooled effect. Those
studies are hypothetical, not recovered observations.

``` r

if (requireNamespace("metafor", quietly = TRUE)) {
  adjusted <- meta_trimfill(effects, estimator = "L0")
  adjusted
  report_table(adjusted)
} else {
  message("Install the optional metafor package to run trim-and-fill.")
}
#>   measure  estimate         se statistic          p      lower     upper
#> 1  Effect 0.1468468 0.06487896  2.263397 0.02361125 0.01968639 0.2740072
#>   prediction_lower prediction_upper
#> 1               NA               NA
```

## Limits to keep in view

Do not use funnel asymmetry tests or trim-and-fill as automatic
corrections. Report which methods were selected, why, and how sensitive
the conclusions are to assumptions about missing studies. Search
strategies and outcome reporting decisions should be documented
independently of these statistical checks.

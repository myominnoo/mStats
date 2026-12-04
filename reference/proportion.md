# Estimate Category Proportions

Estimate the proportion of observations in each category of one or more
variables, optionally within subgroups.

## Usage

``` r
proportion(data, ..., by = NULL, missing = FALSE,
  citype = c("logit", "agresti", "exact", "jeffreys", "normal", "wald",
             "wilson"), level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  Categorical columns selected with tidyselect syntax.

- by:

  Optional column or columns defining subgroups.

- missing:

  Whether missing values in selected columns form a category.

- citype:

  Confidence interval method: logit (the default), Agresti-Coull, exact,
  Jeffreys, normal/Wald, or Wilson.

- level:

  Confidence level as a percentage.

## Value

An `mstats_proportion` report. Its table contains the variable,
category, subgroup, denominator, estimated proportion, standard error,
and confidence limits. Use
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to obtain the table.

## Details

The default logit interval uses a t critical value with the
estimation-sample degrees of freedom. Empty categories and boundary
proportions have undefined logit intervals. Missing subgroup values are
excluded. Category values must be discrete; numeric categories must be
nonnegative integers.

Sampling weights, cluster-robust standard errors, standardization, and
Stata's postestimation commands are not implemented.

## Examples

``` r
d <- data.frame(rating = factor(c("fair", "good", "good", NA)),
                group = c("a", "a", "b", "b"))
proportion(d, rating, by = group, missing = TRUE)
#> --------------------------------------------------------------------------
#> Variable |  Category       Over  Obs  Proportion  Std. err.  [95% CI lower
#> --------------------------------------------------------------------------
#> rating   |      fair  group = a    2         0.5  0.3535534     0.01097979
#> rating   |      good  group = a    2         0.5  0.3535534     0.01097979
#> rating   | (Missing)  group = a    2           0          0              .
#> rating   |      fair  group = b    2           0          0              .
#> rating   |      good  group = b    2         0.5  0.3535534     0.01097979
#> rating   | (Missing)  group = b    2         0.5  0.3535534     0.01097979
#> --------------------------------------------------------------------------
#> ------------------------
#> Variable | [95% CI upper
#> ------------------------
#> rating   |     0.9890202
#> rating   |     0.9890202
#> rating   |             .
#> rating   |             .
#> rating   |     0.9890202
#> rating   |     0.9890202
#> ------------------------
```

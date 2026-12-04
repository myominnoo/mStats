# Symmetry and Marginal Homogeneity Tests for Paired Categories

Test whether matched categorical responses have a symmetric
cross-tabulation and whether their marginal distributions are
homogeneous.

## Usage

``` r
symmetry(data, before, after)
```

## Arguments

- data:

  A data frame with one row per matched pair.

- before:

  Column containing the first categorical response; selected by name.

- after:

  Column containing the second categorical response; selected by name.

## Value

An `mstats_symmetry` report. Its `table` contains the test name,
chi-squared statistic, degrees of freedom, and p-value; `contingency`
contains the paired-category table. Use
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) or
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to obtain the test results.

## Details

The report includes Bowker's asymptotic test of complete table symmetry
and the Stuart-Maxwell asymptotic test of marginal homogeneity.
Incomplete pairs are excluded and counted. Factor levels determine table
order; otherwise, numeric categories are sorted numerically and other
categories alphabetically.

The exact symmetry test, Bickenboller and no-diagonal
marginal-homogeneity tests, linear-trend test, and frequency weights are
not implemented.

## Examples

``` r
d <- data.frame(
  before = c("agree", "agree", "disagree", "disagree", "unsure"),
  after = c("agree", "disagree", "agree", "unsure", "agree")
)
symmetry(d, before, after)
#> Symmetry and marginal homogeneity tests
#> Matched pairs = 5; excluded = 0
#> 
#> Paired-category table
#> -----------------------------------------------
#> Before \ After | agree  disagree  unsure  Total
#> -----------------------------------------------
#> agree          |     1         1       0      2
#> disagree       |     1         0       1      2
#> unsure         |     1         0       0      1
#> -----------------------------------------------
#> 
#> Tests
#> -------------------------------------------------------------
#> Test                                  | chi2  df  Prob > chi2
#> -------------------------------------------------------------
#> Symmetry (asymptotic)                 |    2   3    0.5724067
#> Marginal homogeneity (Stuart-Maxwell) |  0.4   2    0.8187308
#> -------------------------------------------------------------
```

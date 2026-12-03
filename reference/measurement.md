# Scale reliability, intraclass correlation, and standardized mean differences

Measures internal consistency, continuous-rating agreement, and a
two-group standardized mean difference.

## Usage

``` r
alpha(data, ..., standardize = FALSE, item = FALSE)

icc(data, ..., model = c("oneway", "twoway"),
    type = c("agreement", "consistency"), unit = c("single", "average"))

esize(data, outcome, by, hedges = TRUE)
```

## Arguments

- data:

  A data frame.

- ...:

  Bare numeric item or rater variables. Missing records are omitted
  consistently across those variables.

- standardize:

  For `alpha()`, report standardized alpha rather than raw-score alpha.

- item:

  For `alpha()`, print item-rest correlations and alpha after dropping
  each item.

- model:

  For `icc()`, `"oneway"` for one-way random effects or `"twoway"` for
  two-way effects.

- type:

  For two-way `icc()`, whether rater effects count as disagreement
  (`"agreement"`) or are ignored (`"consistency"`).

- unit:

  Report reliability for one rating or the mean of all raters.

- outcome:

  A bare numeric outcome variable.

- by:

  A bare two-level grouping variable.

- hedges:

  Apply Hedges' small-sample correction; otherwise report Cohen's d.

- x:

  A report.

- ...:

  Ignored.

## Details

`alpha()` uses complete records and reports raw and standardized
Cronbach's alpha. `icc()` expects one row per subject and one numeric
column per rater; it implements ICC(1), ICC(2), and ICC(3) forms.
`esize()` uses the pooled standard deviation and a normal-approximation
confidence interval.

## Value

Each function returns an `mstats_report`. `alpha()` has `stats` and an
item table; `icc()` has `stats`; `esize()` has group `table` and
`stats`.

## Examples

``` r
d <- data.frame(item1 = c(1, 2, 3, 4), item2 = c(1, 2, 4, 4),
                item3 = c(1, 3, 3, 4), group = c("A", "A", "B", "B"))
alpha(d, item1, item2, item3, item = TRUE)
#> Scale reliability coefficient: Cronbach's alpha
#> Number of items = 3   Number of observations = 4
#> Alpha = 0.9620   Average interitem correlation = 0.9030
#> 
#> -----------------------------------
#> Item  | Item-rest  Alpha if dropped
#> -----------------------------------
#> item1 |    0.9759            0.9048
#> item2 |    0.9111            0.9600
#> item3 |    0.8898            0.9670
#> -----------------------------------
icc(d, item1, item2, item3)
#> Intraclass correlation ICC(1,1)
#> Subjects = 4   Raters = 3
#> ICC = 0.9082   F( 3 , 6 ) = 30.67   Prob > F = 0.0005
esize(d, item1, by = group)
#> Standardized mean difference for item1 by group
#> ----------------------------
#> Group | Obs  Mean  Std. dev.
#> ----------------------------
#> A     |   2   1.5  0.7071068
#> B     |   2   3.5  0.7071068
#> ----------------------------
#> 
#> Hedges g=-1.6162  95% CI [-4.1362, 0.9037]
```

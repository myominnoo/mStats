# Analysis of variance

Modelled on Stata's `oneway` and `anova`.

## Usage

``` r
oneway(data, response, factor, tabulate = FALSE, bonferroni = FALSE,
       scheffe = FALSE, sidak = FALSE)
anova_model(data, formula, continuous = NULL, sequential = FALSE)
```

## Arguments

- data:

  A data frame.

- response, factor:

  Outcome and grouping variable.

- tabulate:

  Show group summaries.

- bonferroni, scheffe, sidak:

  Pairwise comparisons.

- formula:

  Such as `y ~ a * b`. As in Stata, variables are categorical unless
  named in `continuous`.

- continuous:

  Names of continuous covariates.

- sequential:

  Sequential rather than partial sums of squares.

## Details

Nested and repeated-measures designs are not supported. With empty
cells, partial sums of squares may differ from Stata's, and a warning is
given.

## Value

A report whose `table` is the ANOVA table.

## Examples

``` r
oneway(PlantGrowth, weight, group, bonferroni = TRUE)
#> Analysis of variance
#> --------------------------------------------------------
#>         Source |       SS  df         MS     F  Prob > F
#> --------------------------------------------------------
#> Between groups |  3.76634   2    1.88317  4.85    0.0159
#>  Within groups | 10.49209  27  0.3885959                
#>          Total | 14.25843  29    0.49167                
#> --------------------------------------------------------
#> Bartlett's equal-variances test: chi2(2) = 2.8786  Prob>chi2 = 0.237
#> Comparison of weight by group (bonferroni): row mean - column mean
#> --------------------------------
#>  Row | Column  Difference      P
#> --------------------------------
#> trt1 |   ctrl      -0.371  0.583
#> trt2 |   ctrl       0.494  0.263
#> trt2 |   trt1       0.865  0.013
#> --------------------------------
anova_model(warpbreaks, breaks ~ wool * tension)
#> Number of obs = 54   R-squared = 0.3778
#> Root MSE = 10.94028   Adj R-squared = 0.3129
#> -----------------------------------------------------
#>       Source | Partial SS  df        MS     F  Prob>F
#> -----------------------------------------------------
#>        Model |   3487.704   5  697.5407  5.83  0.0003
#>         wool |   450.6667   1  450.6667  3.77  0.0582
#>      tension |   2034.259   2   1017.13  8.50  0.0007
#> wool#tension |   1002.778   2  501.3889  4.19  0.0210
#>     Residual |   5745.111  48  119.6898              
#>        Total |   9232.815  53  174.2041              
#> -----------------------------------------------------
```

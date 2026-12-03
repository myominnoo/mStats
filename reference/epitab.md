# Tables for epidemiologists

Modelled on Stata's `ir`, `cs`, `cc` and `mcc` and their immediate
forms.

## Usage

``` r
ir(data, case, exposed, time, by = NULL, weight = NULL, standard = NULL,
   ird = FALSE, pool = FALSE, exact = FALSE, level = 95)
iri(a, b, n1, n0, exact = FALSE, level = 95)
cs(data, case, exposed, by = NULL, weight = NULL, or = FALSE, woolf = FALSE,
   exact = FALSE, rd = FALSE, standard = NULL, pool = FALSE, level = 95)
csi(a, b, c, d, or = FALSE, woolf = FALSE, exact = FALSE, level = 95)
cc(data, case, exposed, by = NULL, weight = NULL, woolf = FALSE,
   cornfield = FALSE, exact = FALSE, bd = FALSE, tarone = FALSE,
   standard = NULL, pool = FALSE, level = 95)
cci(a, b, c, d, woolf = FALSE, cornfield = FALSE, exact = FALSE, level = 95)
mcc(data, case_exposed, control_exposed, weight = NULL, level = 95)
mcci(a, b, c, d, level = 95)
reri(data, outcome, exposure1, exposure2)
```

## Arguments

- data:

  A data frame; may be grouped with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html).

- case, exposed, time:

  Variables: case indicator (or number of cases), exposure indicator (0
  or not 0) and person-time.

- by:

  Stratifying variables.

- weight:

  A frequency-weight variable.

- a, b, c, d:

  Cells: exposed cases, unexposed cases, exposed noncases, unexposed
  noncases. For `mcci`, matched pairs by row (case) and column
  (control).

- n1, n0:

  Exposed and unexposed person-time.

- case_exposed, control_exposed:

  Exposure of the case and of its matched control, one pair per row.

- outcome:

  Binary outcome for `reri()`.

- exposure1, exposure2:

  The two binary exposures for `reri()`.

- standard:

  `"istandard"`, `"estandard"` or the name of a weight variable.

- ird, rd:

  Standardize rate or risk differences instead of ratios.

- pool:

  Add the directly pooled estimate.

- or:

  Report odds ratios.

- woolf, cornfield:

  Choose the odds-ratio interval.

- exact:

  Exact p-values.

- bd, tarone:

  Breslow-Day and Tarone tests of homogeneity.

- level:

  Confidence level in percent.

## Value

A report whose `table` holds estimates and limits and whose `stats`
holds tests.

## Examples

``` r
csi(7, 12, 9, 2, exact = TRUE)
#> ----------------------------------------
#>          | Exposed  Unexposed      Total
#> ----------------------------------------
#>    Cases |       7         12         19
#> Noncases |       9          2         11
#>    Total |      16         14         30
#>     Risk |  0.4375  0.8571429  0.6333333
#> ----------------------------------------
#> ------------------------------------------------------------
#>         Measure |   Estimate     [95% CI           ]  Method
#> ------------------------------------------------------------
#> Risk difference | -0.4196429  -0.7240828  -0.1152029        
#>      Risk ratio |  0.5104167   0.2814332   0.9257086        
#> Prev. frac. ex. |  0.4895833  0.07429141   0.7185668        
#> Prev. frac. pop |  0.2611111                                
#> ------------------------------------------------------------
#> 1-sided Fisher's exact P = 0.0212
#> 2-sided Fisher's exact P = 0.0259
cci(4, 386, 4, 1250, level = 90)
#> ---------------------------------------------------
#>          | Exposed  Unexposed  Total  Prop. exposed
#> ---------------------------------------------------
#>    Cases |       4        386    390         0.0103
#> Controls |       4       1250   1254         0.0032
#>    Total |       8       1636   1644         0.0049
#> ---------------------------------------------------
#> -----------------------------------------------------------
#>         Measure |    Estimate    [90% CI          ]  Method
#> -----------------------------------------------------------
#>      Odds ratio |    3.238342  0.7698443   13.59794   exact
#> Attr. frac. ex. |      0.6912  -0.298964  0.9264594   exact
#> Attr. frac. pop | 0.007089231                              
#> -----------------------------------------------------------
#> chi2(1) = 3.07  Pr>chi2 = 0.0799
mcci(8, 8, 3, 8)
#> Matched pairs
#> --------------------------------------------
#> Cases \ Controls | Exposed  Unexposed  Total
#> --------------------------------------------
#>          Exposed |       8          8     16
#>        Unexposed |       3          8     11
#>            Total |      11         16     27
#> --------------------------------------------
#> ------------------------------------------------------
#>    Measure |  Estimate      [95% CI          ]  Method
#> ------------------------------------------------------
#> difference | 0.1851852   -0.0822542  0.4526246        
#>      ratio |  1.454545     0.891101   2.374257        
#> rel. diff. |    0.3125  -0.02436881  0.6493688        
#> odds ratio |  2.666667    0.6400364    15.6064   exact
#> ------------------------------------------------------
#> McNemar's chi2(1) = 2.27  Prob > chi2 = 0.1317
#> Exact McNemar significance probability = 0.2266
#> Proportion with factor: cases 0.5925926, controls 0.4074074
```

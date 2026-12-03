# Nonparametric ROC analysis

Modelled on Stata's `roctab` and `roccomp`.

## Usage

``` r
roctab(data, reference, classifier, detail = FALSE, graph = FALSE,
       weight = NULL, level = 95)
roccomp(data, reference, ..., contrast = NULL, graph = FALSE,
        weight = NULL, level = 95)

# S3 method for class 'mstats_roctab'
print(x, ...)
# S3 method for class 'mstats_roccomp'
print(x, ...)
```

## Arguments

- data:

  A data frame.

- reference:

  True status: 0 for normal, anything else for abnormal.

- classifier:

  A rating or score; higher values suggest abnormal.

- ...:

  Two or more classification variables measured on the same subjects.

- detail:

  Show sensitivity, specificity and likelihood ratios at each cutpoint.

- graph:

  Draw the ROC curves.

- contrast:

  A matrix (or vector) whose rows each add to zero; by default, all
  areas equal.

- weight:

  Frequency weights.

- level:

  Confidence level in percent.

- x:

  A report.

## Details

The area is the Mann–Whitney statistic. Standard errors, and the test
comparing correlated areas, follow DeLong, DeLong and Clarke-Pearson
(1988).

## Value

A report: `stats` and the cutpoint `table` for `roctab`; for `roccomp`,
a `table` of areas, their `vcov` and the test in `stats`.

## Examples

``` r
d <- data.frame(y = mtcars$am, wt = -mtcars$wt, qsec = mtcars$qsec)
roctab(d, y, wt, detail = TRUE)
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
roccomp(d, y, wt, qsec)
#> ------------------------------------------------------
#>      | Obs  ROC area  Std. err.  [95% conf.  interval]
#> ------------------------------------------------------
#> wt   |  32    0.9332     0.0481     0.83890    1.02750
#> qsec |  32    0.3806     0.1100     0.16500    0.59613
#> ------------------------------------------------------
#> H0: area(wt) = area(qsec)
#> chi2(1) = 32.88   Prob>chi2 = 0.0000
```

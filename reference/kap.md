# Interrater agreement

Modelled on Stata's `kap` for two raters.

## Usage

``` r
kap(data, rater1, rater2, wgt = NULL, weight = NULL, absolute = FALSE,
    tab = FALSE)

# S3 method for class 'mstats_kap'
print(x, ...)
```

## Arguments

- data:

  A data frame with one row per subject.

- rater1, rater2:

  The two raters' ratings.

- wgt:

  Agreement weights: `"w"` (1 - \|i - j\| / (k - 1)), `"w2"` (1 -
  ((i - j) / (k - 1))^2), or a symmetric matrix with 1s on the diagonal,
  as Stata's `kapwgt` defines.

- weight:

  Frequency weights.

- absolute:

  Use the rating values themselves, not their order, for the weights,
  and include unused values between the smallest and largest.

- tab:

  Show the table of ratings.

- x:

  A report.

- ...:

  Ignored.

## Details

The standard error is computed under the null hypothesis of no agreement
beyond chance (Fleiss, Cohen and Everitt 1969).

## Value

A report with `stats` (agreement, expected agreement, kappa, standard
error, z and p) and `counts`.

## Examples

``` r
d <- data.frame(a = c(1, 2, 2, 3, 3, 3, 1, 2), b = c(1, 2, 3, 3, 2, 3, 1, 1))
kap(d, a, b)
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    62.50%              32.81%  0.4419     0.2429  1.82  0.0345
kap(d, a, b, wgt = "w", tab = TRUE)
#> ----------------------
#> a     | 1  2  3  Total
#> ----------------------
#> 1     | 2  0  0      2
#> 2     | 1  1  1      3
#> 3     | 0  1  2      3
#> Total | 3  2  3      8
#> ----------------------
#> 
#> Ratings weighted by:
#> 1.0000 0.5000 0.0000
#> 0.5000 1.0000 0.5000
#> 0.0000 0.5000 1.0000
#> 
#> Agreement  Expected agreement   Kappa  Std. err.     Z  Prob>Z
#>    81.25%              54.69%  0.5862     0.2761  2.12  0.0169
```

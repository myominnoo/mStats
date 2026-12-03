# Correlations

Modelled on Stata's `correlate` and `pwcorr`.

## Usage

``` r
correlate(data, ..., covariance = FALSE)
pwcorr(data, ..., obs = FALSE, sig = FALSE, bonferroni = FALSE,
       sidak = FALSE, star = NULL, print = NULL)
```

## Arguments

- data:

  A data frame.

- ...:

  Variables; non-numeric ones are left out.

- covariance:

  Show covariances.

- obs, sig:

  Show observation counts and p-values.

- bonferroni, sidak:

  Adjust p-values for multiple comparisons.

- star, print:

  Significance level for starring or for showing.

## Details

`correlate` drops rows with any missing value; `pwcorr` uses each pair's
complete rows. Weights are not supported.

## Value

A report with the lower triangle in `table`.

## Examples

``` r
correlate(mtcars, mpg, wt, hp)
#> (obs=32)
#> -----------------------------
#>     |     mpg      wt      hp
#> -----------------------------
#> mpg |  1.0000                
#>  wt | -0.8677  1.0000        
#>  hp | -0.7762  0.6587  1.0000
#> -----------------------------
pwcorr(airquality, Ozone, Temp, Wind, sig = TRUE, obs = TRUE)
#> --------------------------------
#>       |   Ozone     Temp    Wind
#> --------------------------------
#> Ozone |  1.0000                 
#>       |                         
#>       |     116                 
#> --------------------------------
#>  Temp |  0.6984   1.0000        
#>       |  0.0000                 
#>       |     116      153        
#> --------------------------------
#>  Wind | -0.6015  -0.4580  1.0000
#>       |  0.0000   0.0000        
#>       |     116      153     153
#> --------------------------------
```

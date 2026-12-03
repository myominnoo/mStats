# Summary statistics

Modelled on Stata's `summarize`.

## Usage

``` r
summ(data, ..., detail = FALSE, separator = 5)

# S3 method for class 'mstats_summ'
print(x, ...)

# S3 method for class 'mstats_report'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)
```

## Arguments

- data:

  A data frame; `dplyr` groups act like Stata's `bysort`.

- ...:

  Variables, using tidyselect syntax. All when empty.

- detail:

  Add percentiles, the four smallest and largest values, variance,
  skewness and kurtosis.

- separator:

  Draw a line after this many variables; 0 for none.

- x:

  A result object.

- row.names, optional:

  Ignored.

## Details

Only numeric and logical variables are summarised; others show 0
observations, as strings do in Stata. Percentiles are `quantile` type 2.
Skewness and kurtosis use central moments divided by the number of
observations; kurtosis is not excess kurtosis. Weights are not
supported.

## Value

An object whose `table` element is a data frame of statistics.
`as.data.frame` returns that table for any mStats report.

## Examples

``` r
summ(mtcars, mpg, wt)
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>      mpg |  32  20.09062   6.026948   10.4   33.9
#>       wt |  32   3.21725  0.9784574  1.513  5.424
#> -------------------------------------------------
summ(mtcars, mpg, detail = TRUE)
#> 
#> mpg
#> ----------------------------------------------------
#>      Percentiles  Smallest
#>  1%         10.4      10.4
#>  5%         10.4      10.4
#> 10%         14.3      13.3      Obs               32
#> 25%        15.35      14.3      Sum            642.9
#> 50%         19.2                Mean        20.09062
#>                    Largest      Std. dev.   6.026948
#> 75%         22.8      30.4
#> 90%         30.4      30.4      Variance     36.3241
#> 95%         32.4      32.4      Skewness   0.6404399
#> 99%         33.9      33.9      Kurtosis    2.799467
#> ----------------------------------------------------
```

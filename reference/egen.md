# Extensions to generate

Modelled on Stata's `egen`: add variables computed with Stata's egen
functions.

## Usage

``` r
egen(data, ...)
```

## Arguments

- data:

  A data frame; group it with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  to work within groups.

- ...:

  Named expressions, such as `avg = mean(x)`.

## Details

Inside `egen` these names have Stata's meaning and take precedence over
base R. Within group: `mean`, `median`, `sd`, `max`, `min`,
`total(x, missing)`, `count`, `pctile(x, p)`, `iqr`, `skew`, `kurt`,
`mode`, `pc(x, prop)`, `std(x, mean, sd)`, `seq(from, to, block)`,
`rank(x, field, track, unique)`, `cut(x, at, icodes)`,
`group(..., missing)` and `tag(..., missing)`. Row by row:
`rowtotal(..., missing)`, `rowmean`, `rowmedian`, `rowmin`, `rowmax`,
`rowsd`, `rowfirst`, `rowlast`, `rowmiss`, `rownonmiss`,
`anycount(..., values)`, `anymatch(..., values)` and
`concat(..., punct)`.

`group` and `tag` number or mark combinations within each group. Missing
values are ignored; `total` treats them as zero.

## Value

`data` with the new variables added.

## Examples

``` r
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(cyl) |>
    egen(avg = mean(mpg), rk = rank(mpg)) |>
    head()
}
#> # A tibble: 6 × 13
#> # Groups:   cyl [3]
#>     mpg   cyl  disp    hp  drat    wt  qsec    vs    am  gear  carb   avg    rk
#>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1  21       6   160   110  3.9   2.62  16.5     0     1     4     4  19.7   5.5
#> 2  21       6   160   110  3.9   2.88  17.0     0     1     4     4  19.7   5.5
#> 3  22.8     4   108    93  3.85  2.32  18.6     1     1     4     1  26.7   3.5
#> 4  21.4     6   258   110  3.08  3.22  19.4     1     0     3     1  19.7   7  
#> 5  18.7     8   360   175  3.15  3.44  17.0     0     0     3     2  15.1  13  
#> 6  18.1     6   225   105  2.76  3.46  20.2     1     0     3     1  19.7   2  
head(egen(airquality, tot = rowtotal(Ozone, Solar.R)))
#>   Ozone Solar.R Wind Temp Month Day tot
#> 1    41     190  7.4   67     5   1 231
#> 2    36     118  8.0   72     5   2 154
#> 3    12     149 12.6   74     5   3 161
#> 4    18     313 11.5   62     5   4 331
#> 5    NA      NA 14.3   56     5   5   0
#> 6    28      NA 14.9   66     5   6  28
```

# Quick look at numeric variables

Modelled on Stata's `inspect`: counts of negative, zero, positive,
integer, non-integer, unique and missing values, with a small histogram.

## Usage

``` r
inspect(data, ...)

# S3 method for class 'mstats_inspect'
print(x, ...)
```

## Arguments

- data:

  A data frame; may be grouped.

- ...:

  Variables, using tidyselect syntax. All when empty.

- x:

  A result object.

## Details

Non-numeric variables are counted as missing. `unique` is `NA` when
there are more than 99 unique values. The histogram has five equal-width
bins.

## Value

An object whose `table` element is a data frame of counts.

## Examples

``` r
inspect(airquality, Ozone, Wind)
#> 
#> Ozone
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |   116       116            0
#> Total    |   116       116            0
#> Missing  |    37                       
#> All      |   153                       
#> ---------------------------------------
#>     1 ####################
#>  34.4 ##########
#>  67.8 ######
#> 101.2 ##
#> 134.6 #
#> (67 unique values)
#> 
#> Wind
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |   153        16          137
#> Total    |   153        16          137
#> Missing  |     0                       
#> All      |   153                       
#> ---------------------------------------
#>  1.7 #####
#>  5.5 ####################
#>  9.3 ###################
#> 13.1 ##########
#> 16.9 ##
#> (31 unique values)
```

# Count observations

Modelled on Stata's `count`.

## Usage

``` r
count_obs(data, ...)

# S3 method for class 'mstats_count'
print(x, ...)
```

## Arguments

- data:

  A data frame; may be grouped.

- ...:

  Conditions on the variables, like Stata's `if`. All must hold.

- x:

  A result object.

## Details

A condition that is `NA` does not count. This differs from Stata, where
a numeric missing value compares as larger than any number.

## Value

An object whose `table` element holds the count `n`.

## Examples

``` r
count_obs(airquality)
#>   153
count_obs(airquality, Ozone > 50, Month == 8)
#>   13
```

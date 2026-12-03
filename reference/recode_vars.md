# Recode numeric variables

Modelled on Stata's `recode`.

## Usage

``` r
recode_vars(data, ..., rules, generate = NULL, prefix = NULL)
```

## Arguments

- data:

  A data frame.

- ...:

  Numeric variables.

- rules:

  Text rules `"old = new 'label'"`. Old values may be numbers, ranges
  such as `1/5` or `min/17`, `.` or `missing`, `nonmissing`, or `else`.
  The first matching rule wins; unmatched values are unchanged.

- generate:

  New variable names.

- prefix:

  Prefix for new variable names.

## Details

Without `generate` or `prefix`, the returned copy has the variables
overwritten. Old value labels are dropped.

## Value

The modified data frame.

## Examples

``` r
r <- recode_vars(airquality, Month, rules = c("5/6 = 1 'early'",
                 "else = 2 'late'"), generate = "period")
tab(r, period)
#> -------------------------------
#> period | Freq.  Percent    Cum.
#> -------------------------------
#>  early |    61    39.87   39.87
#>   late |    92    60.13  100.00
#> -------------------------------
#>  Total |   153   100.00        
#> -------------------------------
```

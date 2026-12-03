# Describe the contents of variables

Modelled on Stata's `codebook`. Reports each variable's type, range,
units, unique and missing values, and then summary statistics, a
tabulation or examples.

## Usage

``` r
codebook(data, ..., tabulate = 9, header = FALSE, compact = FALSE,
         problems = FALSE)

# S3 method for class 'mstats_codebook'
print(x, ...)

# S3 method for class 'mstats_codebook'
as.data.frame(x, row.names = NULL,
              optional = FALSE, ...)
```

## Arguments

- data:

  A data frame or tibble. Data grouped with
  [`dplyr::group_by`](https://dplyr.tidyverse.org/reference/group_by.html)
  is reported group by group, like Stata's `bysort`.

- ...:

  For `codebook`, variables to report, using tidyselect syntax such as
  bare names, strings or
  [`starts_with()`](https://tidyselect.r-lib.org/reference/starts_with.html).
  All variables when empty. Otherwise ignored.

- tabulate:

  A variable with at most this many unique non-missing values is
  tabulated.

- header:

  Also print the dataset name, label and size.

- compact:

  Print one line per variable. Cannot be combined with `header` or
  `problems`.

- problems:

  Print potential problems in place of the detailed report.

- x:

  A result from `codebook`.

- row.names, optional:

  Ignored.

## Details

Percentiles use `quantile` type 2, Stata's default definition. Empty
strings count as missing, as in Stata. For a factor, values are the
level codes and labels are the level names.

Problems checked: constant or all-missing variables, incompletely
value-labelled variables, strings with leading, trailing or embedded
blanks, and non-integer dates.

To restrict observations (Stata's `if` and `in`), filter the data first.
Not covered: `all`, `notes`, `mv`, `detail`, `dots` and `languages()`.

mStats is not affiliated with or endorsed by StataCorp.

## Value

An object of class `mstats_codebook`. `variables` is a data frame with
one row per variable and group; `values` holds tabulations and examples;
`problems` lists potential problems. The other elements control
printing. `as.data.frame` returns `variables`.

## Examples

``` r
codebook(airquality, Ozone, Month)
#> --------------------------------------------------------------------------------
#> Ozone
#> --------------------------------------------------------------------------------
#>           Type: Numeric (int)
#>          Range: [1,168]
#>          Units: 1
#>  Unique values: 67
#>        Missing: 37/153
#>           Mean: 42.12931
#>      Std. dev.: 32.98788
#> 
#>     Percentiles:
#>      10%   25%   50%   75%   90%
#>       11    18  31.5  63.5    89
#> 
#> --------------------------------------------------------------------------------
#> Month
#> --------------------------------------------------------------------------------
#>           Type: Numeric (int)
#>  Unique values: 5
#>        Missing: 0/153
#> 
#>     Tabulation:
#>     Freq.  Value
#>        31  5
#>        30  6
#>        31  7
#>        31  8
#>        30  9
#> 
codebook(iris, compact = TRUE)
#> --------------------------------------------------------------------------------
#> Variable      Obs  Unique      Mean  Min  Max  Label
#> --------------------------------------------------------------------------------
#> Sepal.Length  150      35  5.843333  4.3  7.9
#> Sepal.Width   150      23  3.057333    2  4.4
#> Petal.Length  150      43     3.758    1  6.9
#> Petal.Width   150      22  1.199333  0.1  2.5
#> Species       150       3         .    .    .
#> --------------------------------------------------------------------------------
codebook(mtcars, starts_with("d"), header = TRUE)
#> Dataset: mtcars
#> Observations: 32
#> Variables: 11
#> --------------------------------------------------------------------------------
#> disp
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [71.1,472]
#>          Units: 0.1
#>  Unique values: 27
#>        Missing: 0/32
#>           Mean: 230.7219
#>      Std. dev.: 123.9387
#> 
#>     Percentiles:
#>        10%     25%     50%     75%     90%
#>         79  120.65   196.3     334     400
#> 
#> --------------------------------------------------------------------------------
#> drat
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [2.76,4.93]
#>          Units: 0.01
#>  Unique values: 22
#>        Missing: 0/32
#>           Mean: 3.596563
#>      Std. dev.: 0.5346787
#> 
#>     Percentiles:
#>       10%    25%    50%    75%    90%
#>         3   3.08  3.695   3.92   4.22
#> 
codebook(airquality, problems = TRUE)
#> No problems found

result <- codebook(mtcars)
head(result$variables)
#>   name   type label       kind  n obs missing unique       mean          sd
#> 1  mpg double       continuous 32  32       0     25  20.090625   6.0269481
#> 2  cyl double       tabulation 32  32       0      3   6.187500   1.7859216
#> 3 disp double       continuous 32  32       0     27 230.721875 123.9386938
#> 4   hp double       continuous 32  32       0     22 146.687500  68.5628685
#> 5 drat double       continuous 32  32       0     22   3.596563   0.5346787
#> 6   wt double       continuous 32  32       0     29   3.217250   0.9784574
#>      min     max    p10      p25     p50    p75    p90 units first last
#> 1 10.400  33.900 14.300  15.3500  19.200  22.80  30.40 0.100  <NA> <NA>
#> 2  4.000   8.000  4.000   4.0000   6.000   8.00   8.00 1.000  <NA> <NA>
#> 3 71.100 472.000 79.000 120.6500 196.300 334.00 400.00 0.100  <NA> <NA>
#> 4 52.000 335.000 66.000  96.0000 123.000 180.00 245.00 1.000  <NA> <NA>
#> 5  2.760   4.930  3.000   3.0800   3.695   3.92   4.22 0.010  <NA> <NA>
#> 6  1.513   5.424  1.935   2.5425   3.325   3.65   4.07 0.001  <NA> <NA>
```

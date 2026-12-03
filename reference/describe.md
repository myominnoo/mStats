# Describe the variables in a data frame

Modelled on Stata's `describe` for data in memory. Reports the number of
observations and variables, and each variable's storage type, number of
value labels and variable label.

## Usage

``` r
describe(data, ..., short = FALSE, simple = FALSE,
         numbers = FALSE, fullnames = FALSE)

# S3 method for class 'mstats_describe'
print(x, ...)

# S3 method for class 'mstats_describe'
as.data.frame(x, row.names = NULL,
              optional = FALSE, ...)
```

## Arguments

- data:

  A data frame.

- ...:

  For `describe`, variables to report, in the order wanted, using
  tidyselect syntax such as bare names, strings or
  [`starts_with()`](https://tidyselect.r-lib.org/reference/starts_with.html).
  All variables when empty. Otherwise ignored.

- row.names, optional:

  Ignored.

- short:

  Print only the number of observations and variables, and the dataset
  label.

- simple:

  Print only variable names. Cannot be combined with other options.

- numbers:

  Show each variable's position and cut names to 8 characters. Cannot be
  combined with `fullnames`.

- fullnames:

  Keep names longer than 15 characters whole.

- x:

  A result from `describe`.

## Details

As in Stata, naming variables prints their table without the dataset
header. Storage types are those of R. A character variable is shown as
`str` followed by the length in bytes of its longest value. The “Value
labels” column counts factor levels or `labels` attribute entries.

Not covered: `describe using`, `replace`, sort order, display formats.

mStats is not affiliated with or endorsed by StataCorp.

## Value

An object of class `mstats_describe`: a list with the number of
observations `n`, the number of variables in `data` `k`, the dataset
label `label`, and a data frame `variables` with columns `position`,
`name`, `type`, `value_labels` and `label`. Two further elements,
`varlist` and `options`, control printing. The `print` method returns
`x` invisibly.

## Examples

``` r
describe(airquality)
#> Contains data
#>  Observations: 153
#>     Variables:   6
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> Ozone     int
#> Solar.R   int
#> Wind      double
#> Temp      int
#> Month     int
#> Day       int
#> --------------------------------------------------------------------------------
describe(iris, Species, Sepal.Length)
#> --------------------------------------------------------------------------------
#> Variable      Storage  Value
#> name          type     labels  Variable label
#> --------------------------------------------------------------------------------
#> Species       factor   3
#> Sepal.Length  double
#> --------------------------------------------------------------------------------
describe(mtcars, short = TRUE)
#> Contains data
#>  Observations: 32
#>     Variables: 11
describe(mtcars, simple = TRUE)
#> mpg   cyl   disp  hp    drat  wt    qsec  vs    am    gear  carb

result <- describe(CO2, numbers = TRUE)
result$variables
#>   position      name   type value_labels label
#> 1        1     Plant factor           12      
#> 2        2      Type factor            2      
#> 3        3 Treatment factor            2      
#> 4        4      conc double           NA      
#> 5        5    uptake double           NA      
```

# List observations

Modelled on Stata's `list`.

## Usage

``` r
list_obs(data, ..., rows = NULL, noobs = FALSE, nolabel = FALSE,
         abbreviate = 8, string = NULL, separator = 5, sum = FALSE,
         mean = FALSE, N = FALSE, max_rows = 100)

# S3 method for class 'mstats_list'
print(x, ...)
```

## Arguments

- data:

  A data frame; may be grouped.

- ...:

  Variables, using tidyselect syntax. All when empty.

- rows:

  Row numbers to list, like Stata's `in`.

- noobs:

  Hide observation numbers.

- nolabel:

  Show codes instead of value labels.

- abbreviate:

  Shorten variable names to this length; 0 for none.

- string:

  Cut strings to this many characters.

- separator:

  Draw a line after this many rows; 0 for none.

- sum, mean, N:

  Add a summary line.

- max_rows:

  Most rows to print; `Inf` for all.

- x:

  A result object.

## Details

To filter by a condition (Stata's `if`), filter the data first.

## Value

An object whose `data` element holds the listed rows.

## Examples

``` r
list_obs(mtcars, mpg, wt, rows = 1:8)
#> +---------------
#> |   |  mpg     wt
#> +---------------
#> | 1 |   21   2.62
#> | 2 |   21  2.875
#> | 3 | 22.8   2.32
#> | 4 | 21.4  3.215
#> | 5 | 18.7   3.44
#> +---------------
#> | 6 | 18.1   3.46
#> | 7 | 14.3   3.57
#> | 8 | 24.4   3.19
#> +---------------
list_obs(mtcars, mpg, rows = 1:3, mean = TRUE)
#> +-----------
#> |      |  mpg
#> +-----------
#> |    1 |   21
#> |    2 |   21
#> |    3 | 22.8
#> +-----------
#> | Mean | 21.6
#> +-----------
```

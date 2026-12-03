# One-way and two-way tabulation

Modelled on Stata's `tabulate`. Each variable gets its own one-way
table, as with Stata's `tab1`. For a two-way table, group the data with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first: the tabulated variable runs down the rows and the last grouping
variable across the columns. Any earlier grouping variables split the
output into separate tables, as `by a: tabulate b c` does.

## Usage

``` r
tab(data, ..., missing = FALSE, sort = FALSE, nolabel = FALSE, row = FALSE,
    col = FALSE, cell = FALSE, expected = FALSE, nofreq = FALSE,
    chi2 = FALSE, lrchi2 = FALSE, V = FALSE, exact = FALSE)

# S3 method for class 'mstats_tab'
print(x, ...)
```

## Arguments

- data:

  A data frame. Group it for two-way tables.

- ...:

  One or more variables; each gets its own table.

- missing:

  Treat missing values as a category.

- sort:

  One-way: most frequent first.

- nolabel:

  Show codes instead of value labels.

- row, col, cell:

  Two-way: percentages.

- expected:

  Two-way: expected frequencies.

- nofreq:

  Hide frequencies.

- chi2, lrchi2:

  Pearson and likelihood-ratio chi-squared tests.

- V:

  Cramer's V, signed for a 2 by 2 table.

- exact:

  Fisher's exact test; the one-sided value, for 2 by 2 tables, is the
  smaller tail.

- x:

  A result object.

## Details

Not covered: `gamma`, `taub`, weights, `tab2` and `tabi`.

## Value

An object with a long-format `table` data frame, with a `variable`
column naming the tabulated variable, and, for two-way tables, a `stats`
data frame.

## Examples

``` r
tab(mtcars, cyl)
#> ------------------------------
#>   cyl | Freq.  Percent    Cum.
#> ------------------------------
#>     4 |    11    34.38   34.38
#>     6 |     7    21.88   56.25
#>     8 |    14    43.75  100.00
#> ------------------------------
#> Total |    32   100.00        
#> ------------------------------
tab(mtcars, cyl, gear)
#> ------------------------------
#>   cyl | Freq.  Percent    Cum.
#> ------------------------------
#>     4 |    11    34.38   34.38
#>     6 |     7    21.88   56.25
#>     8 |    14    43.75  100.00
#> ------------------------------
#> Total |    32   100.00        
#> ------------------------------
#> ------------------------------
#>  gear | Freq.  Percent    Cum.
#> ------------------------------
#>     3 |    15    46.88   46.88
#>     4 |    12    37.50   84.38
#>     5 |     5    15.62  100.00
#> ------------------------------
#> Total |    32   100.00        
#> ------------------------------

# two-way: am down the rows, gear across the columns
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(gear) |>
    tab(am, row = TRUE, chi2 = TRUE, exact = TRUE)
}
#> Key: frequency, row percentage
#> Columns: gear
#> -----------------------------------
#>    am |     3      4      5   Total
#> -----------------------------------
#>     0 |    15      4      0      19
#>       | 78.95  21.05   0.00  100.00
#> -----------------------------------
#>     1 |     0      8      5      13
#>       |  0.00  61.54  38.46  100.00
#> -----------------------------------
#> Total |    15     12      5      32
#>       | 46.88  37.50  15.62  100.00
#> -----------------------------------
#> Pearson chi2(2) = 20.9447   Pr = 0.000
#> Fisher's exact = 0.000
```

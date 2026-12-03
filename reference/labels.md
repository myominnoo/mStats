# Label data, variables and values

Modelled on Stata's `label`.

## Usage

``` r
label_data(data, label)
label_variable(data, ...)
label_define(...)
label_values(data, ..., labels)
```

## Arguments

- data:

  A data frame.

- label:

  The dataset label; `NULL` or `""` removes it.

- ...:

  For `label_variable`, `variable = "text"`. For `label_define`,
  `text = value`. For `label_values`, variables.

- labels:

  A set from `label_define`, or `NULL` to detach.

## Details

R has no registry of value labels, so keep a defined set in an object
and attach it with `label_values`. Labels are stored as `haven` and
`labelled` store them.

## Value

The data frame, or for `label_define` a named numeric vector.

## Examples

``` r
yesno <- label_define(no = 0, yes = 1)
d <- label_values(mtcars, am, vs, labels = yesno)
d <- label_variable(d, am = "Manual transmission")
tab(d, am)
#> ------------------------------
#>    am | Freq.  Percent    Cum.
#> ------------------------------
#>    no |    19    59.38   59.38
#>   yes |    13    40.62  100.00
#> ------------------------------
#> Total |    32   100.00        
#> ------------------------------
```

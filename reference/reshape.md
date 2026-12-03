# Reshape between wide and long

Modelled on Stata's `reshape`.

## Usage

``` r
reshape_long(data, stubs, i, j = "j", string = FALSE)
reshape_wide(data, stubs, i, j)
```

## Arguments

- data:

  A data frame.

- stubs:

  Variable name stems as text. `@` marks where the `j` value goes.

- i:

  Identifier variables.

- j:

  For `reshape_long`, the name of the new variable; for `reshape_wide`,
  the existing variable.

- string:

  Allow non-numeric `j` values.

## Details

Reshaping back is not automatic: call the other function.

## Value

The reshaped data frame.

## Examples

``` r
wide <- data.frame(id = 1:2, inc80 = c(5, 6), inc81 = c(7, 8))
long <- reshape_long(wide, "inc", i = id, j = "year")
long
#>   id year inc
#> 1  1   80   5
#> 2  1   81   7
#> 3  2   80   6
#> 4  2   81   8
reshape_wide(long, "inc", i = id, j = year)
#>   id inc80 inc81
#> 1  1     5     7
#> 2  2     6     8
```

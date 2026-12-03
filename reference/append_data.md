# Append data frames

Modelled on Stata's `append`.

## Usage

``` r
append_data(data, ..., generate = NULL, keep = NULL, force = FALSE)
```

## Arguments

- data:

  The first data frame.

- ...:

  Data frames to add underneath.

- generate:

  A new variable numbering the source: 0 for `data`.

- keep:

  Variables to keep.

- force:

  Allow differing types, setting the mismatched values to missing.

## Value

The stacked data frame.

## Examples

``` r
append_data(mtcars[1:2, 1:3], mtcars[3:4, 2:4], generate = "source")
#>   mpg cyl disp  hp source
#> 1  21   6  160  NA      0
#> 2  21   6  160  NA      0
#> 3  NA   4  108  93      1
#> 4  NA   6  258 110      1
```

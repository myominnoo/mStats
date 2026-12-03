# Report, tag or drop duplicate observations

Modelled on Stata's `duplicates`.

## Usage

``` r
duplicates(data, ...,
           action = c("report", "examples", "list", "tag", "drop"),
           generate = NULL, force = FALSE)

# S3 method for class 'mstats_duplicates'
print(x, ...)
```

## Arguments

- data:

  A data frame.

- ...:

  Variables to compare; all when empty.

- action:

  What to do.

- generate:

  With `"tag"`, the new variable, holding the number of other copies.

- force:

  Needed to drop duplicates judged on some variables only.

- x:

  A result object.

## Details

Missing values count as equal. Groups in grouped data are ignored.

## Value

A report object, or for `"tag"` and `"drop"` a data frame.

## Examples

``` r
duplicates(mtcars, cyl, gear)
#> Duplicates in terms of cyl gear
#> ------------------------------
#> copies | observations  surplus
#> ------------------------------
#>      1 |            2        0
#>      2 |            6        3
#>      4 |            4        3
#>      8 |            8        7
#>     12 |           12       11
#> ------------------------------
head(duplicates(mtcars, cyl, action = "tag", generate = "copies"))
#>                    mpg cyl disp  hp drat    wt  qsec vs am gear carb copies
#> Mazda RX4         21.0   6  160 110 3.90 2.620 16.46  0  1    4    4      6
#> Mazda RX4 Wag     21.0   6  160 110 3.90 2.875 17.02  0  1    4    4      6
#> Datsun 710        22.8   4  108  93 3.85 2.320 18.61  1  1    4    1     10
#> Hornet 4 Drive    21.4   6  258 110 3.08 3.215 19.44  1  0    3    1      6
#> Hornet Sportabout 18.7   8  360 175 3.15 3.440 17.02  0  0    3    2     13
#> Valiant           18.1   6  225 105 2.76 3.460 20.22  1  0    3    1      6
```

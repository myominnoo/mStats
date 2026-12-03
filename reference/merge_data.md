# Merge two data frames

Modelled on Stata's `merge`.

## Usage

``` r
merge_data(data, using, by, type = c("1:1", "m:1", "1:m"), keep = NULL,
           keepusing = NULL, generate = "_merge", nogenerate = FALSE,
           update = FALSE, replace = FALSE, assert = NULL, report = TRUE)
```

## Arguments

- data:

  The data in memory (Stata's master).

- using:

  The data to merge in.

- by:

  Key variables.

- type:

  Which side must be unique on the keys. `m:m` is not supported.

- keep, assert:

  Merge results to keep, or the only ones allowed: `"master"`,
  `"using"`, `"match"`, `"match_update"`, `"match_conflict"` or 1 to 5.

- keepusing:

  Variables to take from `using`.

- generate, nogenerate:

  The merge result variable.

- update:

  Fill missing values from `using`.

- replace:

  With `update`, also overwrite differing values.

- report:

  Print a match summary as a message.

## Details

Rows keep the order of `data`, followed by unmatched rows of `using`;
Stata sorts by the keys. Absent values are `NA`. Values of `data` win on
shared variables.

## Value

The merged data frame.

## Examples

``` r
a <- data.frame(id = 1:3, x = c(5, NA, 7))
b <- data.frame(id = 2:4, x = c(6, 7, 8), y = 1:3)
merge_data(a, b, by = id)
#> not matched, from data           1
#> not matched, from using          1
#> matched                          2
#>   id  x  y _merge
#> 1  1  5 NA      1
#> 2  2 NA  1      3
#> 3  3  7  2      3
#> 4  4  8  3      2
merge_data(a, b, by = id, update = TRUE, keep = c("master", "match",
           "match_update"))
#> not matched, from data           1
#> not matched, from using          1
#> matched                          1
#> missing updated                  1
#>   id x  y _merge
#> 1  1 5 NA      1
#> 2  2 6  1      4
#> 3  3 7  2      3
```

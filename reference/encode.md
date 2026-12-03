# Convert between text and labelled numbers

Modelled on Stata's `encode` and `decode`.

## Usage

``` r
encode(data, var, generate, labels = NULL, noextend = FALSE)
decode(data, var, generate)
```

## Arguments

- data:

  A data frame.

- var:

  One variable.

- generate:

  Name of the new variable.

- labels:

  Existing value labels to use.

- noextend:

  Do not add values missing from `labels`.

## Details

`encode` numbers text in sorted (character code) order. Empty text is
missing. `decode` gives `NA` for missing or unlabelled values.

## Value

The data frame with the new variable.

## Examples

``` r
d <- encode(data.frame(s = c("pear", "apple", "pear")), s, generate = "n")
decode(d, n, generate = "back")
#>       s n  back
#> 1  pear 2  pear
#> 2 apple 1 apple
#> 3  pear 2  pear
```

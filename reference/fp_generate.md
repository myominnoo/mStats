# Generate Fractional-Polynomial Terms

Create specified fractional-polynomial transformations of a positive
numeric variable, including repeated powers.

## Usage

``` r
fp_generate(data, x, powers, scale = NULL, center = NULL, zero = FALSE,
  catzero = FALSE, prefix = NULL, center_weights = NULL)
```

## Arguments

- data:

  A data frame.

- x:

  One numeric variable selected with tidyselect syntax.

- powers:

  Finite numeric powers. A zero power means the natural log.

- scale:

  Optional `c(a, b)` transformation `(x + a) / b`.

- center:

  Optional `TRUE` (center at the scaled mean) or one positive value at
  which the transformed terms are centered. When `center_weights` is
  supplied, the mean is weighted.

- zero:

  Set transformed terms to zero for nonpositive scaled inputs.

- catzero:

  Also generate an indicator for nonpositive scaled inputs.

- prefix:

  Optional prefix for generated columns.

- center_weights:

  Optional nonnegative row weights used to calculate the center when
  `center = TRUE`.

## Value

The original data frame with one column per power, named `<x>_1`,
`<x>_2`, and so on. Repeated powers multiply the preceding term by
\\\log(x)\\. Attributes record the powers and explicit
scaling/centering.

## Details

This implements the variable-generation portion of Stata's
`fp generate`. Automatic scaling is not implemented. Use
`center_weights` to reproduce a weighted center; weights are not
inferred from other columns in the data. Without `zero = TRUE`,
nonpositive scaled values are rejected.

## Examples

``` r
d <- data.frame(age = c(20, 30, 40, 50))
fp_generate(d, age, powers = c(-.5, 0, 0), scale = c(-19, 5))
#>   age     age_1      age_2    age_3
#> 1  20 2.2360680 -1.6094379 2.590290
#> 2  30 0.6741999  0.7884574 0.621665
#> 3  40 0.4879500  1.4350845 2.059468
#> 4  50 0.4016097  1.8245493 3.328980
```

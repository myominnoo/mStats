# Direct and indirect standardization

Modelled on Stata's `dstdize` and `istdize`.

## Usage

``` r
dstdize(data, charvar, popvar, strata, by, using = NULL, base = NULL,
        level = 95)
istdize(data, cases, pop, strata, using, popvars = NULL, rate = NULL,
        crude = NULL, by = NULL, level = 95)
```

## Arguments

- data:

  The study data.

- charvar, popvar:

  Events and population size in each row.

- strata:

  Variables defining strata.

- by:

  Variables identifying study populations.

- using:

  A data frame describing the standard population.

- base:

  The `by` value to use as the standard population.

- cases, pop:

  Total events of the study population (one value per population) and
  the stratum sizes.

- popvars:

  Names of the cases and population variables in `using`.

- rate, crude:

  Instead of `popvars`: the stratum-rate variable in `using` and the
  crude rate (a number or variable name).

- level:

  Confidence level in percent.

## Value

A report whose `table` has one row per study population.

## Examples

``` r
d <- data.frame(pop = c(100, 300, 200, 200), cases = c(1, 30, 4, 18),
                age = c(1, 2, 1, 2), town = c("a", "a", "b", "b"))
dstdize(d, cases, pop, age, by = town)
#> 
#> -> town = a
#> -------------------------------------------------------------
#> Stratum | Pop.  Cases  Pop. dist.    Rate  Std. dist.     s*P
#> -------------------------------------------------------------
#>       1 |  100      1       0.250  0.0100       0.375  0.0037
#>       2 |  300     30       0.750  0.1000       0.625  0.0625
#> -------------------------------------------------------------
#> Adjusted cases = 26.5
#> Crude rate     = 0.0775
#> Adjusted rate  = 0.06625
#> [95% CI: 0.04380782, 0.08869218]
#> 
#> -> town = b
#> -------------------------------------------------------------
#> Stratum | Pop.  Cases  Pop. dist.    Rate  Std. dist.     s*P
#> -------------------------------------------------------------
#>       1 |  200      4       0.500  0.0200       0.375  0.0075
#>       2 |  200     18       0.500  0.0900       0.625  0.0562
#> -------------------------------------------------------------
#> Adjusted cases = 25.5
#> Crude rate     = 0.055
#> Adjusted rate  = 0.06375
#> [95% CI: 0.03791546, 0.08958454]
```

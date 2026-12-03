# Declare and split survival-time data

Modelled on Stata's `stset` and `stsplit`.

## Usage

``` r
stset(data, time, failure = NULL, failure_values = NULL, id = NULL,
      enter = NULL, origin = NULL, scale = 1, exit = NULL, time0 = NULL)
stsplit(data, newvar, at = NULL, every = NULL, after = NULL, trim = FALSE)
```

## Arguments

- data:

  A data frame; for `stsplit`, one declared with `stset` and an `id`.

- time:

  Time at the end of each record.

- failure, failure_values:

  Event variable, and the codes that mean failure (any nonzero value by
  default).

- id:

  Subject identifier.

- enter, origin, exit, time0:

  Entry time, time zero, last time, and start of each record; a
  variable, number or expression. Giving `exit` keeps records after a
  subject's first failure.

- scale:

  Divides time, for example 365.25 for years.

- newvar:

  Name of the variable recording each interval.

- at, every:

  Split points.

- after:

  Measure the split points from this time rather than from the origin.

- trim:

  Exclude time before the first and after the last point.

## Details

The result carries `_t0`, `_t`, `_d` and `_st`, which the other survival
commands use. Subsetting rows keeps these columns, but `stsplit` needs
the settings stored by `stset`.

## Value

The data frame with survival columns.

## Examples

``` r
d <- data.frame(id = 1:3, t = c(5, 8, 3), dead = c(1, 0, 1))
s <- stset(d, t, failure = dead, id = id)
stsplit(s, band, at = c(2, 4))
#>   id t dead _st _d _t _t0 _origin _id band
#> 1  1 2   NA   1  0  2   0       0   1    0
#> 2  1 4   NA   1  0  4   2       0   1    2
#> 3  1 5    1   1  1  5   4       0   1    4
#> 4  2 2   NA   1  0  2   0       0   2    0
#> 5  2 4   NA   1  0  4   2       0   2    2
#> 6  2 8    0   1  0  8   4       0   2    4
#> 7  3 2   NA   1  0  2   0       0   3    0
#> 8  3 3    1   1  1  3   2       0   3    2
```

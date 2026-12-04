# Describe, summarize and compare survival-time data

Survival-time summaries modelled on Stata's `stdescribe`, `stsum`,
`stir` and `stptime`.

## Usage

``` r
stdescribe(data)
stsum(data, by = NULL)
stvary(data, ...)
stir(data, exposure, level = 95)
stmh(data, exposure, strata, level = 95)
ltable(data, interval = 1)
stptime(data, by = NULL, at = NULL, trim = FALSE, per = 1, level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset`](https://myominnoo.github.io/mStats/reference/stset.md).

- by:

  A grouping variable for separate summaries or person-time rates.

- ...:

  Variables to summarize with `stvary()`; when omitted, all data
  variables except survival setup columns are summarized.

- exposure:

  A binary variable; its higher level is the exposed group.

- strata:

  A categorical variable defining Mantel–Haenszel strata for `stmh()`.

- at:

  Upper endpoints of analysis-time intervals.

- trim:

  Exclude time outside the intervals named by `at`.

- per:

  Units of analysis time per reported rate.

- level:

  Confidence level in percent.

- interval:

  Width of the life-table intervals used by `ltable()`.

## Details

`stdescribe()` reports how the declared records are arranged, including
gaps between records for an id. `stsum()` reports time at risk,
incidence rate, subjects and Kaplan–Meier survival quartiles. `stir()`
compares unadjusted incidence rates in two exposure groups. `stptime()`
partitions each record's person-time across the requested intervals; an
event belongs to the interval containing its exit time. `stmh()`
combines stratum-specific incidence-rate comparisons as a
Mantel–Haenszel rate ratio. `stvary()` reports subject counts for
within-subject constant and varying values, and for never, always, or
sometimes missing values.

## Value

A report with a `table`; `stir()` also has `stats`.

## Examples

``` r
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
stdescribe(s)
#> ------------------------------------------------------
#> Category           | total         V2  V3     V4    V5
#> ------------------------------------------------------
#> Number of subjects |   228          .   .      .     .
#> Number of records  |   228          1   1      1     1
#> Entry time (first) |     .          0   0      0     0
#> Exit time (final)  |     .   305.2325   5  255.5  1022
#> Subjects with gap  |     0          .   .      .     .
#> Time on gap        |     0          .   .      .     .
#> Time at risk       | 69593   305.2325   5  255.5  1022
#> Failures           |   165  0.7236842   0      1     1
#> ------------------------------------------------------
stsum(s, by = sex)
#> -------------------------------------------------------------
#> sex   | Time at risk  Incidence rate  Subjects  25%  50%  75%
#> -------------------------------------------------------------
#> 1     |   39086.0000       0.0028655       138  144  270  457
#> 2     |   30507.0000       0.0017373        90  226  426  687
#> -------------------------------------------------------------
#> Total |   69593.0000       0.0023709       228  170  310  550
#> -------------------------------------------------------------
stir(s, sex)
#> Incidence-rate comparison
#> 
#> ------------------------------------------
#> sex | Failures        Time  Incidence rate
#> ------------------------------------------
#> 1   |      112  39086.0000       0.0028655
#> 2   |       53  30507.0000       0.0017373
#> ------------------------------------------
#> Rate ratio = 0.6063
#> [95% CI 0.4373, 0.8406]
stmh(s, sex, inst)
#> Mantel--Haenszel incidence-rate ratio
#> 
#> -------------------------------------------------------------------
#> inst | Exposed fail.  Unexposed fail.  Exposed time  Unexposed time
#> -------------------------------------------------------------------
#> 1    |             7               20      4222.000        5636.000
#> 2    |             2                2       808.000         329.000
#> 3    |             7                8      3197.000        3583.000
#> 4    |             1                3       293.000        1656.000
#> 5    |             1                5      1365.000        1106.000
#> 6    |             4                8      1418.000        2551.000
#> 7    |             2                4       674.000        1787.000
#> 10   |             3                1       946.000         283.000
#> 11   |             5                6      2002.000        3292.000
#> 12   |             5               13      3102.000        3855.000
#> 13   |             3                9      2504.000        4050.000
#> 15   |             1                3      1044.000        1029.000
#> 16   |             5                7      2700.000        2870.000
#> 21   |             3                8       594.000        1982.000
#> 22   |             3               10      2538.000        4130.000
#> 26   |             1                1      1683.000         222.000
#> 32   |             0                2      1244.000         291.000
#> 33   |             0                1       173.000         105.000
#> -------------------------------------------------------------------
#> Rate ratio = 0.6267  [95% CI 0.4467, 0.8793]
stptime(s, at = c(100, 300, 600), per = 1000)
#> Estimated person-time and incidence rate
#> 
#> -----------------------------------------------------------------
#> Cohort      | Person-time  Failures      Rate   [95% CI         ]
#> -----------------------------------------------------------------
#> (0 - 100]   |  21325.0000        31  1.453693  1.022333  2.067059
#> (100 - 300] |  29224.0000        70  2.395292  1.895049  3.027586
#> (300 - 600] |  15175.0000        47  3.097199  2.327066  4.122206
#> > 600       |   3869.0000        17  4.393900  2.731514  7.068006
#> -----------------------------------------------------------------
```

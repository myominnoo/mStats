# Describe, summarize and compare survival-time data

Survival-time summaries modelled on Stata's `stdescribe`, `stsum`,
`stir` and `stptime`.

## Usage

``` r
stdescribe(data)
stsum(data, by = NULL)
stir(data, exposure, level = 95)
ltable(data, interval = 1)
stptime(data, by = NULL, at = NULL, trim = FALSE, per = 1, level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset`](https://myominnoo.github.io/mStats/reference/stset.md).

- by:

  A grouping variable for separate summaries or person-time rates.

- exposure:

  A binary variable; its higher level is the exposed group.

- at:

  Upper endpoints of analysis-time intervals.

- trim:

  Exclude time outside the intervals named by `at`.

- per:

  Units of analysis time per reported rate.

- level:

  Confidence level in percent.

## Details

`stdescribe()` reports how the declared records are arranged, including
gaps between records for an id. `stsum()` reports time at risk,
incidence rate, subjects and Kaplan–Meier survival quartiles. `stir()`
compares unadjusted incidence rates in two exposure groups. `stptime()`
partitions each record's person-time across the requested intervals; an
event belongs to the interval containing its exit time.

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

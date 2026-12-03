# Onsets by time interval for an epidemic curve

Counts cases by day, week, month, year or hour of onset and lists every
interval from the first to the last, including those with no cases. The
result plots directly as a column chart, for example with
[`ggplot2::geom_col()`](https://ggplot2.tidyverse.org/reference/geom_bar.html).

## Usage

``` r
epi_curve(data, onset, interval = "day")

# S3 method for class 'mstats_epi_curve'
print(x, ...)
```

## Arguments

- data:

  A data frame. Group it with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  to count separately for each group; all groups share the same
  intervals.

- onset:

  A date or date-time variable.

- interval:

  One of `"hour"`, `"day"`, `"week"`, `"month"` or `"year"`. Weeks start
  on Monday.

- x:

  A result object.

- ...:

  Not used.

## Value

An object with a `table` data frame holding `period`, `cases` and
`cumulative`, with the grouping columns first when the data are grouped.
Observations with a missing onset are not counted; their number is in
`n_missing`.

## Examples

``` r
d <- data.frame(onset = as.Date("2024-03-01") + c(0, 0, 1, 3, 3, 3, 6))
epi_curve(d, onset)
#> Onsets by day: onset
#> ------------------------------
#> day        | Cases  Cumulative
#> ------------------------------
#> 2024-03-01 |     2           2
#> 2024-03-02 |     1           3
#> 2024-03-03 |     0           3
#> 2024-03-04 |     3           6
#> 2024-03-05 |     0           6
#> 2024-03-06 |     0           6
#> 2024-03-07 |     1           7
#> ------------------------------
epi_curve(d, onset, "week")
#> Onsets by week: onset
#> ------------------------------
#> week       | Cases  Cumulative
#> ------------------------------
#> 2024-02-26 |     3           3
#> 2024-03-04 |     4           7
#> ------------------------------
```

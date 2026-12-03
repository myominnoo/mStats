# Working with dates

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Turning text into dates, building dates from parts, and calculating with
them, using [lubridate](https://lubridate.tidyverse.org/). This follows
UCLA OARC’s module [Reading dates into Stata and using date
variables](https://stats.oarc.ucla.edu/stata/modules/using-dates-in-stata/).

``` r

library(mStats)
library(dplyr)
library(lubridate)
```

The examples use the 2013 outbreak of influenza A(H7N9) in China, a line
list of 136 cases from the outbreaks package, with the dates on which
each case fell ill, went to hospital and had an outcome recorded.

## About the data and the methods

> **Data.**
> [`outbreaks::fluH7N9_china_2013`](https://rdrr.io/pkg/outbreaks/man/fluH7N9_china_2013.html):
> a line list of 136 cases of influenza A(H7N9) in China in 2013, with
> dates of onset, hospitalisation and outcome. Some dates are missing.
>
> **Methods.** `lubridate` parses text into `Date` values and calculates
> intervals, such as the delay from onset to hospitalisation. Dates
> count days, so differences are in days.

## R’s dates

Stata stores a date as the number of days since 1 January 1960 and needs
a `%d` format to show it. R’s `Date` class counts days since 1 January
1970 but always prints as a date, so there is no format step. The
outbreak data already hold real dates:

``` r

flu <- outbreaks::fluH7N9_china_2013 |> as_tibble()
flu |>
  select(case_id, date_of_onset, date_of_hospitalisation, date_of_outcome) |>
  head(4)
#> # A tibble: 4 × 4
#>   case_id date_of_onset date_of_hospitalisation date_of_outcome
#>   <fct>   <date>        <date>                  <date>         
#> 1 1       2013-02-19    NA                      2013-03-04     
#> 2 2       2013-02-27    2013-03-03              2013-03-10     
#> 3 3       2013-03-09    2013-03-19              2013-04-09     
#> 4 4       2013-03-19    2013-03-27              NA
```

## Text to dates

Dates often arrive as text. lubridate’s parsers are named after the
order of the parts:
[`dmy()`](https://lubridate.tidyverse.org/reference/ymd.html) for day,
month, year;
[`mdy()`](https://lubridate.tidyverse.org/reference/ymd.html) for month,
day, year; and so on. Like Stata’s
[`date()`](https://lubridate.tidyverse.org/reference/date.html), they
accept many ways of writing the same date. Here are the first four onset
dates typed as text, in different styles:

``` r

typed <- tibble::tribble(
  ~case, ~onset_text,
      1, " 19 Feb 2013",
      2, "27 Feb 2013",
      3, " 9 Mar 2013",
      4, "19 March 2013"
)

typed |>
  mutate(onset = dmy(onset_text))
#> # A tibble: 4 × 3
#>    case onset_text      onset     
#>   <dbl> <chr>           <date>    
#> 1     1 " 19 Feb 2013"  2013-02-19
#> 2     2 "27 Feb 2013"   2013-02-27
#> 3     3 " 9 Mar 2013"   2013-03-09
#> 4     4 "19 March 2013" 2013-03-19
```

Mixed separators are fine in one column:

``` r

mdy(c("4-12-1990", "4.12.1990", "Apr 12, 1990", "Apr12,1990",
      "April 12, 1990", "4/12.1990", "Apr121990"))
#> [1] "1990-04-12" "1990-04-12" "1990-04-12" "1990-04-12" "1990-04-12"
#> [6] "1990-04-12" "1990-04-12"
```

lubridate even reads `"Apr121990"`, which Stata’s
[`date()`](https://lubridate.tidyverse.org/reference/date.html) turns
into a missing value. A date it cannot read becomes `NA` with a warning,
so check for missing values after parsing.

## Dates from parts

When month, day and year are in separate columns,
[`make_date()`](https://lubridate.tidyverse.org/reference/make_datetime.html)
combines them, as Stata’s
[`mdy()`](https://lubridate.tidyverse.org/reference/ymd.html) does:

``` r

parts <- tibble::tribble(
  ~month, ~day, ~year,
       2,   19,  2013,
       2,   27,  2013,
       3,    9,  2013,
       3,   19,  2013
)

parts <- parts |>
  mutate(onset = make_date(year, month, day))
parts
#> # A tibble: 4 × 4
#>   month   day  year onset     
#>   <dbl> <dbl> <dbl> <date>    
#> 1     2    19  2013 2013-02-19
#> 2     2    27  2013 2013-02-27
#> 3     3     9  2013 2013-03-09
#> 4     3    19  2013 2013-03-19
```

With two-digit years, add the century yourself before combining. Adding
2000 is only right if every date is in the 2000s:

``` r

tibble::tibble(month = 2, day = 19, year = 13) |>
  mutate(onset = make_date(year + 2000, month, day))
#> # A tibble: 1 × 4
#>   month   day  year onset     
#>   <dbl> <dbl> <dbl> <date>    
#> 1     2    19    13 2013-02-19
```

## Calculating with dates

Subtracting dates gives the days between them. The delay from onset to
hospital admission is a standard outbreak measure:

``` r

flu |>
  mutate(delay = as.numeric(date_of_hospitalisation - date_of_onset)) |>
  select(case_id, date_of_onset, date_of_hospitalisation, delay) |>
  head(6)
#> # A tibble: 6 × 4
#>   case_id date_of_onset date_of_hospitalisation delay
#>   <fct>   <date>        <date>                  <dbl>
#> 1 1       2013-02-19    NA                         NA
#> 2 2       2013-02-27    2013-03-03                  4
#> 3 3       2013-03-09    2013-03-19                 10
#> 4 4       2013-03-19    2013-03-27                  8
#> 5 5       2013-03-19    2013-03-30                 11
#> 6 6       2013-03-21    2013-03-28                  7
```

Cases with a missing date have a missing delay. For ages, lubridate’s
[`interval()`](https://lubridate.tidyverse.org/reference/interval.html)
and `%/%` count whole years correctly, birthdays included. That avoids
the error that dividing days by 365.25 makes near a birthday. A patient
born on 11 July 1948 who fell ill on 19 February 2013 was 64:

``` r

interval(ymd("1948-07-11"), ymd("2013-02-19")) %/% years(1)
#> [1] 64
```

## Parts of a date

``` r

flu |>
  filter(!is.na(date_of_onset)) |>
  mutate(m = month(date_of_onset), d = day(date_of_onset),
         y = year(date_of_onset),
         weekday = wday(date_of_onset, label = TRUE)) |>
  select(case_id, date_of_onset, m, d, y, weekday) |>
  head(4)
#> # A tibble: 4 × 6
#>   case_id date_of_onset     m     d     y weekday
#>   <fct>   <date>        <dbl> <int> <dbl> <ord>  
#> 1 1       2013-02-19        2    19  2013 Tue    
#> 2 2       2013-02-27        2    27  2013 Wed    
#> 3 3       2013-03-09        3     9  2013 Sat    
#> 4 4       2013-03-19        3    19  2013 Tue
```

[`wday()`](https://lubridate.tidyverse.org/reference/day.html) counts
Sunday as 1 by default; Stata’s `dow()` counts it as 0. `label = TRUE`
avoids the question by showing the day’s name.

## Dates in mStats

mStats commands show dates as dates.
[`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) reports
the earliest and latest:

``` r

summ(flu, date_of_onset, date_of_hospitalisation)
#> ---------------------------------------------
#>     Variable | Obs  Mean  Std. dev.  Min  Max
#> ---------------------------------------------
#> date_of_on~t |   0                           
#> date_of_ho~n |   0                           
#> ---------------------------------------------
list_obs(flu, case_id, date_of_onset, rows = 1:5)
#> +-----------------------
#> |   | case_id    date_o~t
#> +-----------------------
#> | 1 |       1  2013-02-19
#> | 2 |       2  2013-02-27
#> | 3 |       3  2013-03-09
#> | 4 |       4  2013-03-19
#> | 5 |       5  2013-03-19
#> +-----------------------
```

## How to read these results, and caveats

- **Order matters when parsing.**
  [`dmy()`](https://lubridate.tidyverse.org/reference/ymd.html) and
  [`mdy()`](https://lubridate.tidyverse.org/reference/ymd.html) give
  different dates for `04-05-2013`. Use the parser that matches your
  source; check a few values by eye.
- **Failed parses become `NA`.** lubridate warns when it cannot parse
  some values. Count `NA`s before and after parsing.
- **Missing dates propagate.** A date difference with a missing date is
  `NA`, and cases with no hospitalisation date drop out of delay
  summaries.
- **Two-digit years** are guessed; write four digits where possible.
- **Date-times and time zones.** A date-time converted to a date uses
  the time zone, which can move it by a day.
- **Negative intervals** (hospitalised before onset) usually signal a
  data-entry error: look at them before summarising.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R with lubridate |
|----|----|
| `date(s, "DMY")` | `dmy(s)` |
| `date(s, "MDY")` | `mdy(s)` |
| `mdy(m, d, y)` | `make_date(y, m, d)` |
| `format d %d` | not needed |
| `month(d)`, `day(d)`, `year(d)` | `month(d)`, `day(d)`, `year(d)` |
| `dow(d)` | `wday(d) - 1`, or `wday(d, label = TRUE)` |
| `hosp - onset` | `date_of_hospitalisation - date_of_onset` |
| `(mdy(2,19,2013) - d) / 365.25` | `interval(d, ymd("2013-02-19")) %/% years(1)` |

------------------------------------------------------------------------

Next: [Labelling data, variables and
values](https://myominnoo.github.io/mStats/articles/labelling.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).

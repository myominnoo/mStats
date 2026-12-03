# Working with dates

Turning text into dates, building dates from parts, and calculating with
them, using [lubridate](https://lubridate.tidyverse.org/). This follows
UCLA OARC’s module [Reading dates into Stata and using date
variables](https://stats.oarc.ucla.edu/stata/modules/using-dates-in-stata/).

``` r

library(mStats)
library(dplyr)
library(lubridate)
```

## R’s dates

Stata stores a date as the number of days since 1 January 1960 and needs
a `%d` format to show it. R’s `Date` class counts days since 1 January
1970 but always prints as a date, so there is no format step.

## Text to dates

lubridate’s parsers are named after the order of the parts:
[`dmy()`](https://lubridate.tidyverse.org/reference/ymd.html) for day,
month, year;
[`mdy()`](https://lubridate.tidyverse.org/reference/ymd.html) for month,
day, year; and so on. Like Stata’s
[`date()`](https://lubridate.tidyverse.org/reference/date.html), they
accept many ways of writing the same date:

``` r

people <- tibble::tribble(
  ~name,  ~bday,
  "John", " 1 Jan 1960",
  "Mary", "11 Jul 1955",
  "Kate", "12 Nov 1962",
  "Mark", " 8 Jun 1959"
)

people |>
  mutate(birthday = dmy(bday))
#> # A tibble: 4 × 3
#>   name  bday          birthday  
#>   <chr> <chr>         <date>    
#> 1 John  " 1 Jan 1960" 1960-01-01
#> 2 Mary  "11 Jul 1955" 1955-07-11
#> 3 Kate  "12 Nov 1962" 1962-11-12
#> 4 Mark  " 8 Jun 1959" 1959-06-08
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

births <- tibble::tribble(
  ~month, ~day, ~year,
       7,   11,  1948,
       1,    1,  1960,
      10,   15,  1970,
      12,   10,  1971
)

births <- births |>
  mutate(birthday = make_date(year, month, day))
births
#> # A tibble: 4 × 4
#>   month   day  year birthday  
#>   <dbl> <dbl> <dbl> <date>    
#> 1     7    11  1948 1948-07-11
#> 2     1     1  1960 1960-01-01
#> 3    10    15  1970 1970-10-15
#> 4    12    10  1971 1971-12-10
```

With two-digit years, add the century yourself before combining. Adding
1900 is only right if every date is in the 1900s:

``` r

tibble::tibble(month = 7, day = 11, year = 48) |>
  mutate(birthday = make_date(year + 1900, month, day))
#> # A tibble: 1 × 4
#>   month   day  year birthday  
#>   <dbl> <dbl> <dbl> <date>    
#> 1     7    11    48 1948-07-11
```

## Calculating with dates

Subtracting dates gives the days between them. For ages, lubridate’s
[`interval()`](https://lubridate.tidyverse.org/reference/interval.html)
and `%/%` count whole years correctly, birthdays included. That avoids
the error that dividing days by 365.25 makes near a birthday:

``` r

births |>
  mutate(
    days_to_2000 = as.numeric(ymd("2000-01-01") - birthday),
    age_2000 = interval(birthday, ymd("2000-01-01")) %/% years(1)
  )
#> # A tibble: 4 × 6
#>   month   day  year birthday   days_to_2000 age_2000
#>   <dbl> <dbl> <dbl> <date>            <dbl>    <dbl>
#> 1     7    11  1948 1948-07-11        18801       51
#> 2     1     1  1960 1960-01-01        14610       40
#> 3    10    15  1970 1970-10-15        10670       29
#> 4    12    10  1971 1971-12-10        10249       28
```

## Parts of a date

``` r

births |>
  mutate(m = month(birthday), d = day(birthday), y = year(birthday),
         weekday = wday(birthday, label = TRUE))
#> # A tibble: 4 × 8
#>   month   day  year birthday       m     d     y weekday
#>   <dbl> <dbl> <dbl> <date>     <dbl> <int> <dbl> <ord>  
#> 1     7    11  1948 1948-07-11     7    11  1948 Sun    
#> 2     1     1  1960 1960-01-01     1     1  1960 Fri    
#> 3    10    15  1970 1970-10-15    10    15  1970 Thu    
#> 4    12    10  1971 1971-12-10    12    10  1971 Fri
```

[`wday()`](https://lubridate.tidyverse.org/reference/day.html) counts
Sunday as 1 by default; Stata’s `dow()` counts it as 0. `label = TRUE`
avoids the question by showing the day’s name.

## Dates in mStats

mStats commands show dates as dates.
[`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) reports
the earliest and latest:

``` r

summ(births, birthday)
#> -----------------------------------------
#> Variable | Obs  Mean  Std. dev.  Min  Max
#> -----------------------------------------
#> birthday |   0                           
#> -----------------------------------------
list_obs(births, birthday)
#> +--------------
#> |   |   birthday
#> +--------------
#> | 1 | 1948-07-11
#> | 2 | 1960-01-01
#> | 3 | 1970-10-15
#> | 4 | 1971-12-10
#> +--------------
```

## Quick reference

| Stata | R with lubridate |
|----|----|
| `date(s, "DMY")` | `dmy(s)` |
| `date(s, "MDY")` | `mdy(s)` |
| `mdy(m, d, y)` | `make_date(y, m, d)` |
| `format d %d` | not needed |
| `month(d)`, `day(d)`, `year(d)` | `month(d)`, `day(d)`, `year(d)` |
| `dow(d)` | `wday(d) - 1`, or `wday(d, label = TRUE)` |
| `(mdy(1,1,2000) - d) / 365.25` | `interval(d, ymd("2000-01-01")) %/% years(1)` |

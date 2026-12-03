# Describing data with mStats

This vignette works through the commands in UCLA OARC’s Stata learning
module [Descriptive information and
statistics](https://stats.oarc.ucla.edu/stata/modules/descriptive-information-and-statistics/).
Each section gives the Stata command, then the mStats code that does the
same job.

## Loading the data

The module uses Stata’s `auto` data, which has 74 cars and 12 variables.
Stata loads it with `sysuse auto`. In R, read the file from Stata Press
with haven:

``` r

library(mStats)
library(dplyr)
auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

R keeps data in a named object, so every mStats command takes the data
as its first argument. The UCLA page uses an older copy of the file:
there, `headroom`, `displacement` and `gear_ratio` are called `hdroom`,
`displ` and `gratio`, and the rows come in a different order.

## Getting an overview of the file

### `describe`

`describe` reports how many observations and variables there are, then
lists each variable with its type and label.

``` r

describe(auto)
#> Contains data
#>  Observations: 74
#>     Variables: 12
#> Label: 1978 automobile data
#> --------------------------------------------------------------------------------
#> Variable      Storage  Value
#> name          type     labels  Variable label
#> --------------------------------------------------------------------------------
#> make          str17            Make and model
#> price         double           Price
#> mpg           double           Mileage (mpg)
#> rep78         double           Repair record 1978
#> headroom      double           Headroom (in.)
#> trunk         double           Trunk space (cu. ft.)
#> weight        double           Weight (lbs.)
#> length        double           Length (in.)
#> turn          double           Turn circle (ft.)
#> displacement  double           Displacement (cu. in.)
#> gear_ratio    double           Gear ratio
#> foreign       double   2       Car origin
#> --------------------------------------------------------------------------------
```

### `codebook`

`codebook` gives a summary of each variable: its range, number of unique
and missing values, and either a frequency table or the mean, standard
deviation and percentiles. Here it is shown for five variables. Use
`codebook(auto)` to cover every variable.

``` r

codebook(auto, price, mpg, rep78, headroom, foreign)
#> --------------------------------------------------------------------------------
#> price                                                                      Price
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [3291,15906]
#>          Units: 1
#>  Unique values: 74
#>        Missing: 0/74
#>           Mean: 6165.257
#>      Std. dev.: 2949.496
#> 
#>     Percentiles:
#>        10%     25%     50%     75%     90%
#>       3895    4195  5006.5    6342   11385
#> 
#> --------------------------------------------------------------------------------
#> mpg                                                                Mileage (mpg)
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [12,41]
#>          Units: 1
#>  Unique values: 21
#>        Missing: 0/74
#>           Mean: 21.2973
#>      Std. dev.: 5.785503
#> 
#>     Percentiles:
#>     10%  25%  50%  75%  90%
#>      14   18   20   25   29
#> 
#> --------------------------------------------------------------------------------
#> rep78                                                         Repair record 1978
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>  Unique values: 5
#>        Missing: 5/74
#> 
#>     Tabulation:
#>     Freq.  Value
#>         2  1
#>         8  2
#>        30  3
#>        18  4
#>        11  5
#>         5  .
#> 
#> --------------------------------------------------------------------------------
#> headroom                                                          Headroom (in.)
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>  Unique values: 8
#>        Missing: 0/74
#> 
#>     Tabulation:
#>     Freq.  Value
#>         4  1.5
#>        13  2
#>        14  2.5
#>        13  3
#>        15  3.5
#>        10  4
#>         4  4.5
#>         1  5
#> 
#> --------------------------------------------------------------------------------
#> foreign                                                               Car origin
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>  Unique values: 2
#>        Missing: 0/74
#> 
#>     Tabulation:
#>     Freq.  Value
#>        52  0  Domestic
#>        22  1  Foreign
```

### `inspect`

`inspect` counts how many values of each variable are negative, zero,
positive, whole numbers or missing. It is a fast way to spot odd values.

``` r

inspect(auto, price, mpg, rep78, headroom, foreign)
#> 
#> price: Price
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |    74        74            0
#> Total    |    74        74            0
#> Missing  |     0                       
#> All      |    74                       
#> ---------------------------------------
#>  3291 ####################
#>  5814 #####
#>  8337 ###
#> 10860 ##
#> 13380 ##
#> (74 unique values)
#> 
#> mpg: Mileage (mpg)
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |    74        74            0
#> Total    |    74        74            0
#> Missing  |     0                       
#> All      |    74                       
#> ---------------------------------------
#>   12 ###########
#> 17.8 ####################
#> 23.6 ##########
#> 29.4 ####
#> 35.2 #
#> (21 unique values)
#> 
#> rep78: Repair record 1978
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |    69        69            0
#> Total    |    69        69            0
#> Missing  |     5                       
#> All      |    74                       
#> ---------------------------------------
#>   1 ##
#> 1.8 ######
#> 2.6 ####################
#> 3.4 ############
#> 4.2 ########
#> (5 unique values)
#> 
#> headroom: Headroom (in.)
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |    74        37           37
#> Total    |    74        37           37
#> Missing  |     0                       
#> All      |    74                       
#> ---------------------------------------
#> 1.5 #############
#> 2.2 ##########
#> 2.9 ####################
#> 3.6 ########
#> 4.3 ####
#> (8 unique values)
#> 
#> foreign: Car origin
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |    52        52            0
#> Positive |    22        22            0
#> Total    |    74        74            0
#> Missing  |     0                       
#> All      |    74                       
#> ---------------------------------------
#>   0 ####################
#> 0.2 
#> 0.4 
#> 0.6 
#> 0.8 #########
#> (2 unique values)
```

### `list`

Stata’s `list make price mpg rep78 foreign in 1/10` becomes
[`list_obs()`](https://myominnoo.github.io/mStats/reference/list_obs.md).
`in 1/10` becomes `rows = 1:10`.

``` r

list_obs(auto, make, price, mpg, rep78, foreign, rows = 1:10)
#> +-----------------------------------------------
#> |    |          make  price  mpg  rep78   foreign
#> +-----------------------------------------------
#> |  1 |   AMC Concord   4099   22      3  Domestic
#> |  2 |     AMC Pacer   4749   17      3  Domestic
#> |  3 |    AMC Spirit   3799   22      .  Domestic
#> |  4 | Buick Century   4816   20      3  Domestic
#> |  5 | Buick Electra   7827   15      4  Domestic
#> +-----------------------------------------------
#> |  6 | Buick LeSabre   5788   18      3  Domestic
#> |  7 |    Buick Opel   4453   26      .  Domestic
#> |  8 |   Buick Regal   5189   20      3  Domestic
#> |  9 | Buick Riviera  10372   16      3  Domestic
#> | 10 | Buick Skylark   4082   19      3  Domestic
#> +-----------------------------------------------
```

## Creating tables

### One-way tables

`tabulate` is
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) in
mStats. It shows the count, percentage and cumulative percentage for
each value. Missing values of `rep78` are left out, as in Stata.

``` r

tab(auto, rep78)
#> ------------------------------
#> rep78 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |     2     2.90    2.90
#>     2 |     8    11.59   14.49
#>     3 |    30    43.48   57.97
#>     4 |    18    26.09   84.06
#>     5 |    11    15.94  100.00
#> ------------------------------
#> Total |    69   100.00        
#> ------------------------------
tab(auto, foreign)
#> ---------------------------------
#>  foreign | Freq.  Percent    Cum.
#> ---------------------------------
#> Domestic |    52    70.27   70.27
#>  Foreign |    22    29.73  100.00
#> ---------------------------------
#>    Total |    74   100.00        
#> ---------------------------------
```

`foreign` has value labels, so the table shows Domestic and Foreign. Add
`nolabel = TRUE` to see the codes 0 and 1 instead.

### Several one-way tables

Stata’s `tab1 rep78 foreign` makes one table per variable.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) does this
whenever you give it more than one variable:

``` r

tab(auto, rep78, foreign)
#> ------------------------------
#> rep78 | Freq.  Percent    Cum.
#> ------------------------------
#>     1 |     2     2.90    2.90
#>     2 |     8    11.59   14.49
#>     3 |    30    43.48   57.97
#>     4 |    18    26.09   84.06
#>     5 |    11    15.94  100.00
#> ------------------------------
#> Total |    69   100.00        
#> ------------------------------
#> ---------------------------------
#>  foreign | Freq.  Percent    Cum.
#> ---------------------------------
#> Domestic |    52    70.27   70.27
#>  Foreign |    22    29.73  100.00
#> ---------------------------------
#>    Total |    74   100.00        
#> ---------------------------------
```

### Table with a bar plot

`tabulate rep78, plot` draws a bar of stars next to each value.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) has no
plot option, but the counts are kept in `$table`, so one line draws the
bars:

``` r

x <- tab(auto, rep78)
cat(paste0(x$table$value, " | ", strrep("*", x$table$freq)), sep = "\n")
#> 1 | **
#> 2 | ********
#> 3 | ******************************
#> 4 | ******************
#> 5 | ***********
```

### Two-way tables

For a cross-tabulation, group the data by the variable you want across
the columns, then tabulate the one you want down the rows. This is
Stata’s `tabulate rep78 foreign`:

``` r

auto |>
  group_by(foreign) |>
  tab(rep78)
#> Columns: foreign
#> --------------------------------
#> rep78 | Domestic  Foreign  Total
#> --------------------------------
#>     1 |        2        0      2
#>     2 |        8        0      8
#>     3 |       27        3     30
#>     4 |        9        9     18
#>     5 |        2        9     11
#> --------------------------------
#> Total |       48       21     69
#> --------------------------------
```

### Column percentages

Stata’s `column` option is `col = TRUE`. Add `nofreq = TRUE` to show
only the percentages. As in Stata, the order of the options makes no
difference.

``` r

auto |>
  group_by(foreign) |>
  tab(rep78, col = TRUE)
#> Key: frequency, column percentage
#> Columns: foreign
#> ---------------------------------
#> rep78 | Domestic  Foreign   Total
#> ---------------------------------
#>     1 |        2        0       2
#>       |     4.17     0.00    2.90
#> ---------------------------------
#>     2 |        8        0       8
#>       |    16.67     0.00   11.59
#> ---------------------------------
#>     3 |       27        3      30
#>       |    56.25    14.29   43.48
#> ---------------------------------
#>     4 |        9        9      18
#>       |    18.75    42.86   26.09
#> ---------------------------------
#>     5 |        2        9      11
#>       |     4.17    42.86   15.94
#> ---------------------------------
#> Total |       48       21      69
#>       |   100.00   100.00  100.00
#> ---------------------------------

auto |>
  group_by(foreign) |>
  tab(rep78, col = TRUE, nofreq = TRUE)
#> Columns: foreign
#> ---------------------------------
#> rep78 | Domestic  Foreign   Total
#> ---------------------------------
#>     1 |     4.17     0.00    2.90
#>     2 |    16.67     0.00   11.59
#>     3 |    56.25    14.29   43.48
#>     4 |    18.75    42.86   26.09
#>     5 |     4.17    42.86   15.94
#> ---------------------------------
#> Total |   100.00   100.00  100.00
#> ---------------------------------
```

## Summary statistics

### `summarize`

`summarize` is
[`summ()`](https://myominnoo.github.io/mStats/reference/summ.md), since
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
already belongs to dplyr. It gives the number of observations, mean,
standard deviation, minimum and maximum.

``` r

summ(auto, mpg)
#> --------------------------------------------
#> Variable | Obs     Mean  Std. dev.  Min  Max
#> --------------------------------------------
#>      mpg |  74  21.2973   5.785503   12   41
#> --------------------------------------------
summ(auto, mpg, price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  74   21.2973   5.785503    12     41
#>    price |  74  6165.257   2949.496  3291  15906
#> ------------------------------------------------
```

### Detailed summary

`summarize mpg, detail` becomes `detail = TRUE`. It adds percentiles,
the four smallest and largest values, variance, skewness and kurtosis.

``` r

summ(auto, mpg, detail = TRUE)
#> 
#> Mileage (mpg)
#> ----------------------------------------------------
#>      Percentiles  Smallest
#>  1%           12        12
#>  5%           14        12
#> 10%           14        14      Obs               74
#> 25%           18        14      Sum             1576
#> 50%           20                Mean         21.2973
#>                    Largest      Std. dev.   5.785503
#> 75%           25        34
#> 90%           29        35      Variance    33.47205
#> 95%           34        35      Skewness   0.9487176
#> 99%           41        41      Kurtosis    3.975005
#> ----------------------------------------------------
```

### Summaries by group

In Stata you `sort foreign` and then run `by foreign: summarize mpg`. In
R, group the data with
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first. No sorting is needed.

``` r

auto |>
  group_by(foreign) |>
  summ(mpg)
#> 
#> -> foreign = 0
#> ---------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min  Max
#> ---------------------------------------------
#>      mpg |  52  19.82692   4.743297   12   34
#> ---------------------------------------------
#> 
#> -> foreign = 1
#> ---------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min  Max
#> ---------------------------------------------
#>      mpg |  22  24.77273   6.611187   14   41
#> ---------------------------------------------
```

### Table of summaries

`tabulate foreign, summarize(mpg)` gives the mean, standard deviation
and count of one variable for each group.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) has no
[`summarize()`](https://dplyr.tidyverse.org/reference/summarise.html)
option, but
[`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md)
on grouped data gives the same numbers:

``` r

auto |>
  group_by(foreign) |>
  tabstat(mpg, statistics = c("mean", "sd", "n"))
#> -------------------
#> foreign  |      mpg
#> -------------------
#> Domestic |         
#>   mean   | 19.82692
#>   sd     | 4.743297
#>   n      |       52
#> -------------------
#> Foreign  |         
#>   mean   | 24.77273
#>   sd     | 6.611187
#>   n      |       22
#> -------------------
#> Total    |         
#>   mean   |  21.2973
#>   sd     | 5.785503
#>   n      |       74
#> -------------------

auto |>
  group_by(rep78) |>
  tabstat(price, statistics = c("mean", "sd", "n"))
#> -----------------
#> rep78  |    price
#> -----------------
#> 1      |         
#>   mean |   4564.5
#>   sd   | 522.5519
#>   n    |        2
#> -----------------
#> 2      |         
#>   mean | 5967.625
#>   sd   | 3579.357
#>   n    |        8
#> -----------------
#> 3      |         
#>   mean | 6429.233
#>   sd   |  3525.14
#>   n    |       30
#> -----------------
#> 4      |         
#>   mean |   6071.5
#>   sd   | 1709.608
#>   n    |       18
#> -----------------
#> 5      |         
#>   mean |     5913
#>   sd   | 2615.763
#>   n    |       11
#> -----------------
#> Total  |         
#>   mean | 6146.043
#>   sd   |  2912.44
#>   n    |       69
#> -----------------
```

## Quick reference

| Stata | mStats |
|----|----|
| `describe` | `describe(auto)` |
| `codebook` | `codebook(auto)` |
| `inspect` | `inspect(auto)` |
| `list make mpg in 1/10` | `list_obs(auto, make, mpg, rows = 1:10)` |
| `tabulate rep78` | `tab(auto, rep78)` |
| `tab1 rep78 foreign` | `tab(auto, rep78, foreign)` |
| `tabulate rep78 foreign, column` | `auto \|> group_by(foreign) \|> tab(rep78, col = TRUE)` |
| `summarize mpg, detail` | `summ(auto, mpg, detail = TRUE)` |
| `by foreign: summarize mpg` | `auto \|> group_by(foreign) \|> summ(mpg)` |
| `tabulate foreign, summarize(mpg)` | `auto \|> group_by(foreign) \|> tabstat(mpg, statistics = c("mean", "sd", "n"))` |

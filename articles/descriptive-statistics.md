# Describing data with mStats

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

This vignette works through the commands in UCLA OARC’s Stata learning
module [Descriptive information and
statistics](https://stats.oarc.ucla.edu/stata/modules/descriptive-information-and-statistics/).
Each section gives the Stata command, then the mStats code that does the
same job. The module uses a file of cars; here the examples use a small
epidemiology dataset instead, so the numbers differ from the module’s.

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births in one London hospital. Each row is one baby.
> Variables: birth weight in grams (`bweight`), weeks of gestation
> (`gestwks`), preterm (`preterm`, 1 = under 37 weeks), maternal age,
> maternal hypertension and sex. Ten babies have no recorded gestation,
> so `gestwks` and `preterm` have missing values. The data are an
> example from a teaching package, not a sample you can generalise from.
>
> **Methods.** Everything here is descriptive: counts, percentages,
> means, standard deviations and percentiles. None of it tests a
> hypothesis. A difference between two groups in these tables is a
> difference in this sample only.

## Loading the data

The `births` data in the Epi package record 500 singleton births in a
London hospital: birth weight, weeks of gestation, whether the birth was
preterm, maternal age, maternal hypertension and the baby’s sex. Stata
would load example data with `sysuse`. In R,
[`data()`](https://rdrr.io/r/utils/data.html) loads a dataset from a
package:

``` r

library(mStats)
library(dplyr)
data(births, package = "Epi")

births <- births |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

R keeps data in a named object, so every mStats command takes the data
as its first argument. The `sex` variable is stored as 1 and 2; the
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) step
gives it labels, so tables show Male and Female.

## Getting an overview of the file

### `describe`

`describe` reports how many observations and variables there are, then
lists each variable with its type and label.

``` r

describe(births)
#> Contains data
#>  Observations: 500
#>     Variables:   8
#> --------------------------------------------------------------------------------
#> Variable  Storage  Value
#> name      type     labels  Variable label
#> --------------------------------------------------------------------------------
#> id        double
#> bweight   double
#> lowbw     double
#> gestwks   double
#> preterm   double
#> matage    double
#> hyp       double
#> sex       factor   2
#> --------------------------------------------------------------------------------
```

### `codebook`

`codebook` gives a summary of each variable: its range, number of unique
and missing values, and either a frequency table or the mean, standard
deviation and percentiles. Here it is shown for five variables. Use
`codebook(births)` to cover every variable.

``` r

codebook(births, bweight, gestwks, preterm, matage, sex)
#> --------------------------------------------------------------------------------
#> bweight
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [628,4553]
#>          Units: 1
#>  Unique values: 438
#>        Missing: 0/500
#>           Mean: 3136.884
#>      Std. dev.: 637.4515
#> 
#>     Percentiles:
#>        10%     25%     50%     75%     90%
#>     2401.5    2861  3188.5  3551.5  3805.5
#> 
#> --------------------------------------------------------------------------------
#> gestwks
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [24.69,43.16]
#>  Unique values: 335
#>        Missing: 10/500
#>           Mean: 38.72186
#>      Std. dev.: 2.314167
#> 
#>     Percentiles:
#>        10%     25%     50%     75%     90%
#>      36.37   37.94  39.125   40.09  40.895
#> 
#> --------------------------------------------------------------------------------
#> preterm
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>  Unique values: 2
#>        Missing: 10/500
#> 
#>     Tabulation:
#>     Freq.  Value
#>       427  0
#>        63  1
#>        10  .
#> 
#> --------------------------------------------------------------------------------
#> matage
#> --------------------------------------------------------------------------------
#>           Type: Numeric (double)
#>          Range: [23,43]
#>          Units: 1
#>  Unique values: 21
#>        Missing: 0/500
#>           Mean: 34.028
#>      Std. dev.: 3.897897
#> 
#>     Percentiles:
#>     10%  25%  50%  75%  90%
#>      29   31   34   37   39
#> 
#> --------------------------------------------------------------------------------
#> sex
#> --------------------------------------------------------------------------------
#>           Type: Factor
#>  Unique values: 2
#>        Missing: 0/500
#> 
#>     Tabulation:
#>     Freq.  Value
#>       264  1  Male
#>       236  2  Female
```

### `inspect`

`inspect` counts how many values of each variable are negative, zero,
positive, whole numbers or missing. It is a fast way to spot odd values.

``` r

inspect(births, bweight, gestwks, preterm, matage, sex)
#> 
#> bweight
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |   500       500            0
#> Total    |   500       500            0
#> Missing  |     0                       
#> All      |   500                       
#> ---------------------------------------
#>  628 #
#> 1413 ##
#> 2198 ##########
#> 2983 ####################
#> 3768 #####
#> (More than 99 unique values)
#> 
#> gestwks
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |   490         2          488
#> Total    |   490         2          488
#> Missing  |    10                       
#> All      |   500                       
#> ---------------------------------------
#> 24.69 #
#> 28.38 #
#> 32.08 ###
#> 35.77 ####################
#> 39.47 ###################
#> (More than 99 unique values)
#> 
#> preterm
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |   427       427            0
#> Positive |    63        63            0
#> Total    |   490       490            0
#> Missing  |    10                       
#> All      |   500                       
#> ---------------------------------------
#>   0 ####################
#> 0.2 
#> 0.4 
#> 0.6 
#> 0.8 ###
#> (2 unique values)
#> 
#> matage
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |   500       500            0
#> Total    |   500       500            0
#> Missing  |     0                       
#> All      |   500                       
#> ---------------------------------------
#> 23 ##
#> 27 ##########
#> 31 ####################
#> 35 ####################
#> 39 ########
#> (21 unique values)
#> 
#> sex
#> ---------------------------------------
#>          | Total  Integers  Nonintegers
#> ---------------------------------------
#> Negative |     0         0            0
#> Zero     |     0         0            0
#> Positive |     0         0            0
#> Total    |     0         0            0
#> Missing  |   500                       
#> All      |   500                       
#> ---------------------------------------
#> (0 unique values)
```

### `list`

Stata’s `list id bweight gestwks preterm sex in 1/10` becomes
[`list_obs()`](https://myominnoo.github.io/mStats/reference/list_obs.md).
`in 1/10` becomes `rows = 1:10`.

``` r

list_obs(births, id, bweight, gestwks, preterm, sex, rows = 1:10)
#> +------------------------------------------
#> |    | id  bweight  gestwks  preterm     sex
#> +------------------------------------------
#> |  1 |  1     2974    38.52        0  Female
#> |  2 |  2     3270        .        .    Male
#> |  3 |  3     2620    38.15        0  Female
#> |  4 |  4     3751     39.8        0    Male
#> |  5 |  5     3200    38.89        0    Male
#> +------------------------------------------
#> |  6 |  6     3673    40.97        0  Female
#> |  7 |  7     3628    42.14        0  Female
#> |  8 |  8     3773    40.21        0    Male
#> |  9 |  9     3960    42.03        0  Female
#> | 10 | 10     3405    39.33        0    Male
#> +------------------------------------------
```

## Creating tables

### One-way tables

`tabulate` is
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) in
mStats. It shows the count, percentage and cumulative percentage for
each value. Missing values of `preterm` (ten babies have no gestation
recorded) are left out, as in Stata.

``` r

tab(births, preterm)
#> --------------------------------
#> preterm | Freq.  Percent    Cum.
#> --------------------------------
#>       0 |   427    87.14   87.14
#>       1 |    63    12.86  100.00
#> --------------------------------
#>   Total |   490   100.00        
#> --------------------------------
tab(births, sex)
#> -------------------------------
#>    sex | Freq.  Percent    Cum.
#> -------------------------------
#>   Male |   264    52.80   52.80
#> Female |   236    47.20  100.00
#> -------------------------------
#>  Total |   500   100.00        
#> -------------------------------
```

`sex` has labels, so the table shows Male and Female. A variable with
value labels also accepts `nolabel = TRUE`, which shows the codes
instead.

### Several one-way tables

Stata’s `tab1 preterm sex` makes one table per variable.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) does this
whenever you give it more than one variable:

``` r

tab(births, preterm, sex)
#> --------------------------------
#> preterm | Freq.  Percent    Cum.
#> --------------------------------
#>       0 |   427    87.14   87.14
#>       1 |    63    12.86  100.00
#> --------------------------------
#>   Total |   490   100.00        
#> --------------------------------
#> -------------------------------
#>    sex | Freq.  Percent    Cum.
#> -------------------------------
#>   Male |   264    52.80   52.80
#> Female |   236    47.20  100.00
#> -------------------------------
#>  Total |   500   100.00        
#> -------------------------------
```

### Table with a bar plot

`tabulate preterm, plot` draws a bar of stars next to each value.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) has no
plot option, but the counts are kept in `$table`, so one line draws the
bars:

``` r

x <- tab(births, preterm)
cat(paste0(x$table$value, " | ", strrep("*", x$table$freq)), sep = "\n")
#> 0 | *******************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************************
#> 1 | ***************************************************************
```

### Two-way tables

For a cross-tabulation, group the data by the variable you want across
the columns, then tabulate the one you want down the rows. This is
Stata’s `tabulate preterm sex`:

``` r

births |>
  group_by(sex) |>
  tab(preterm)
#> Columns: sex
#> -----------------------------
#> preterm | Male  Female  Total
#> -----------------------------
#>       0 |  225     202    427
#>       1 |   31      32     63
#> -----------------------------
#>   Total |  256     234    490
#> -----------------------------
```

### Column percentages

Stata’s `column` option is `col = TRUE`. Add `nofreq = TRUE` to show
only the percentages. As in Stata, the order of the options makes no
difference.

``` r

births |>
  group_by(sex) |>
  tab(preterm, col = TRUE)
#> Key: frequency, column percentage
#> Columns: sex
#> --------------------------------
#> preterm |   Male  Female   Total
#> --------------------------------
#>       0 |    225     202     427
#>         |  87.89   86.32   87.14
#> --------------------------------
#>       1 |     31      32      63
#>         |  12.11   13.68   12.86
#> --------------------------------
#>   Total |    256     234     490
#>         | 100.00  100.00  100.00
#> --------------------------------

births |>
  group_by(sex) |>
  tab(preterm, col = TRUE, nofreq = TRUE)
#> Columns: sex
#> --------------------------------
#> preterm |   Male  Female   Total
#> --------------------------------
#>       0 |  87.89   86.32   87.14
#>       1 |  12.11   13.68   12.86
#> --------------------------------
#>   Total | 100.00  100.00  100.00
#> --------------------------------
```

## Summary statistics

### `summarize`

`summarize` is
[`summ()`](https://myominnoo.github.io/mStats/reference/summ.md), since
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
already belongs to dplyr. It gives the number of observations, mean,
standard deviation, minimum and maximum.

``` r

summ(births, gestwks)
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>  gestwks | 490  38.72186   2.314167  24.69  43.16
#> -------------------------------------------------
summ(births, gestwks, bweight)
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>  gestwks | 490  38.72186   2.314167  24.69  43.16
#>  bweight | 500  3136.884   637.4515    628   4553
#> -------------------------------------------------
```

### Detailed summary

`summarize gestwks, detail` becomes `detail = TRUE`. It adds
percentiles, the four smallest and largest values, variance, skewness
and kurtosis.

``` r

summ(births, gestwks, detail = TRUE)
#> 
#> gestwks
#> ---------------------------------------------------
#>      Percentiles  Smallest
#>  1%        28.04     24.69
#>  5%        34.34     26.95
#> 10%        36.37     27.33      Obs             490
#> 25%        37.94     27.99      Sum        18973.71
#> 50%       39.125                Mean       38.72186
#>                    Largest      Std. dev.  2.314167
#> 75%        40.09      42.2
#> 90%       40.895      42.3      Variance   5.355371
#> 95%        41.13     42.86      Skewness   -2.17692
#> 99%        42.14     43.16      Kurtosis   10.42072
#> ---------------------------------------------------
```

### Summaries by group

In Stata you `sort sex` and then run `by sex: summarize gestwks`. In R,
group the data with
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
first. No sorting is needed.

``` r

births |>
  group_by(sex) |>
  summ(gestwks)
#> 
#> -> sex = Male
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min   Max
#> ------------------------------------------------
#>  gestwks | 256  38.75574   2.078102  27.99  42.3
#> ------------------------------------------------
#> 
#> -> sex = Female
#> -------------------------------------------------
#> Variable | Obs      Mean  Std. dev.    Min    Max
#> -------------------------------------------------
#>  gestwks | 234  38.68479   2.551564  24.69  43.16
#> -------------------------------------------------
```

### Table of summaries

`tabulate sex, summarize(gestwks)` gives the mean, standard deviation
and count of one variable for each group.
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) has no
[`summarize()`](https://dplyr.tidyverse.org/reference/summarise.html)
option, but
[`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md)
on grouped data gives the same numbers:

``` r

births |>
  group_by(sex) |>
  tabstat(gestwks, statistics = c("mean", "sd", "n"))
#> -----------------
#> sex    |  gestwks
#> -----------------
#> Male   |         
#>   mean | 38.75574
#>   sd   | 2.078102
#>   n    |      256
#> -----------------
#> Female |         
#>   mean | 38.68479
#>   sd   | 2.551564
#>   n    |      234
#> -----------------
#> Total  |         
#>   mean | 38.72186
#>   sd   | 2.314167
#>   n    |      490
#> -----------------

births |>
  group_by(preterm) |>
  tabstat(bweight, statistics = c("mean", "sd", "n"))
#> ------------------
#> preterm |  bweight
#> ------------------
#> 0       |         
#>   mean  |     3281
#>   sd    | 482.0946
#>   n     |      427
#> ------------------
#> 1       |         
#>   mean  | 2168.825
#>   sd    | 733.8153
#>   n     |       63
#> ------------------
#> Total   |         
#>   mean  | 3138.006
#>   sd    |  640.013
#>   n     |      490
#> ------------------
```

### How to read these results

- **Missing data.** `codebook` and `inspect` both show 10 of 500 missing
  for `gestwks` and `preterm`.
  [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) and
  [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) drop
  them, so those tables use 490 babies and the `sex` table uses 500.
  Always compare the table total with the number of rows.
- **Preterm.** 63 of 490 babies (12.9%) were preterm. The share is
  similar for boys (12.1%) and girls (13.7%), within what chance allows
  in a sample this size.
- **Gestation is skewed.** The mean (38.7 weeks) sits below the median
  (39.1) and the skewness is negative (-2.2): a few very early births
  pull the mean down. The median and percentiles describe a typical baby
  better than the mean here.
- **Birth weight and preterm.** Preterm babies average about 2,169 g
  against 3,281 g for term babies. Preterm is partly defined by early
  delivery, so the gap is expected, not a finding.

## Caveats and what to do

| Problem | Why it matters | What to do |
|----|----|----|
| Missing values are dropped silently by [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) and [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) | Percentages use a smaller denominator | Check `Total` against the row count; look at [`inspect()`](https://myominnoo.github.io/mStats/reference/inspect.md) first |
| Mean and SD on skewed data | Misleading for `gestwks` | Report median and percentiles (`detail = TRUE`) |
| Percentages without a test | Small differences may be chance | Use the tests in the statistical-tests vignette |
| Unlabelled codes | `1`/`2` are easy to misread | Label factors, as `sex` is labelled above |

## Quick reference

| Stata | mStats |
|----|----|
| `describe` | `describe(births)` |
| `codebook` | `codebook(births)` |
| `inspect` | `inspect(births)` |
| `list id bweight in 1/10` | `list_obs(births, id, bweight, rows = 1:10)` |
| `tabulate preterm` | `tab(births, preterm)` |
| `tab1 preterm sex` | `tab(births, preterm, sex)` |
| `tabulate preterm sex, column` | `births \|> group_by(sex) \|> tab(preterm, col = TRUE)` |
| `summarize gestwks, detail` | `summ(births, gestwks, detail = TRUE)` |
| `by sex: summarize gestwks` | `births \|> group_by(sex) \|> summ(gestwks)` |
| `tabulate sex, summarize(gestwks)` | `births \|> group_by(sex) \|> tabstat(gestwks, statistics = c("mean", "sd", "n"))` |

------------------------------------------------------------------------

Next: [Getting
help](https://myominnoo.github.io/mStats/articles/getting-help.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).

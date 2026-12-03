# How mStats commands are written

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Stata commands share one shape:
`[by varlist:] command [varlist] [if exp] [in range] [, options]`.
mStats keeps the same parts but writes them the R way. This vignette
follows UCLA OARC’s module [An overview of Stata
syntax](https://stats.oarc.ucla.edu/stata/modules/an-overview-of-stata-syntax/).

``` r

library(mStats)
library(dplyr)

births <- MASS::birthwt
```

| Stata part | In mStats |
|----|----|
| the data in memory | the first argument, usually piped in with `\|>` |
| `varlist` | bare column names, or tidyselect helpers |
| `if exp` | [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) before the command |
| `in range` | [`slice()`](https://dplyr.tidyverse.org/reference/slice.html) before the command |
| `, options` | named arguments |
| `by varlist:` | [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) before the command |

## About the data and the methods

> **Data.**
> [`MASS::birthwt`](https://rdrr.io/pkg/MASS/man/birthwt.html): 189
> babies born at Baystate Medical Center in 1986. `bwt` is birth weight
> in grams, `low` flags weights under 2,500 g, `smoke` is mother’s
> smoking in pregnancy (1 = yes), `age` is mother’s age in years.
>
> **Methods.** The summaries are descriptive (count, mean, SD, minimum,
> maximum). The point of the page is the command syntax, not the
> statistics.

## The data and the variables

With no variables, a command covers every column, as in Stata:

``` r

summ(births)
#> ------------------------------------------------
#> Variable | Obs        Mean  Std. dev.  Min   Max
#> ------------------------------------------------
#>      low | 189   0.3121693  0.4646093    0     1
#>      age | 189     23.2381   5.298678   14    45
#>      lwt | 189    129.8148   30.57938   80   250
#>     race | 189    1.846561  0.9183422    1     3
#>    smoke | 189   0.3915344  0.4893898    0     1
#> ------------------------------------------------
#>      ptl | 189   0.1957672  0.4933419    0     3
#>       ht | 189  0.06349206  0.2444936    0     1
#>       ui | 189   0.1481481  0.3561903    0     1
#>      ftv | 189   0.7936508   1.059286    0     6
#>      bwt | 189    2944.587   729.2143  709  4990
#> ------------------------------------------------
```

Name the variables you want:

``` r

summ(births, age, lwt, bwt)
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>      age | 189   23.2381   5.298678   14    45
#>      lwt | 189  129.8148   30.57938   80   250
#>      bwt | 189  2944.587   729.2143  709  4990
#> ----------------------------------------------
```

tidyselect helpers pick columns by pattern, which Stata does with
wildcards such as `l*`:

``` r

summ(births, starts_with("l"))
#> ----------------------------------------------
#> Variable | Obs       Mean  Std. dev.  Min  Max
#> ----------------------------------------------
#>      low | 189  0.3121693  0.4646093    0    1
#>      lwt | 189   129.8148   30.57938   80  250
#> ----------------------------------------------
summ(births, age:smoke)
#> ----------------------------------------------
#> Variable | Obs       Mean  Std. dev.  Min  Max
#> ----------------------------------------------
#>      age | 189    23.2381   5.298678   14   45
#>      lwt | 189   129.8148   30.57938   80  250
#>     race | 189   1.846561  0.9183422    1    3
#>    smoke | 189  0.3915344  0.4893898    0    1
#> ----------------------------------------------
```

## Subsets of rows

`if` becomes
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html).
Conditions separated by commas must all hold:

``` r

births |>
  filter(smoke == 1) |>
  summ(age, bwt)
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>      age |  74  22.94595   5.047424   14    35
#>      bwt |  74  2771.919   659.6349  709  4238
#> ----------------------------------------------

births |>
  filter(smoke == 1, age < 25) |>
  summ(age, bwt)
#> -----------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min   Max
#> -----------------------------------------------
#>      age |  48     19.75   2.329277    14    24
#>      bwt |  48  2813.229   627.5775  1790  4238
#> -----------------------------------------------
```

`in 1/10` becomes `slice(1:10)`:

``` r

births |>
  slice(1:10) |>
  summ()
#> ---------------------------------------------
#> Variable | Obs    Mean  Std. dev.   Min   Max
#> ---------------------------------------------
#>      low |  10       0          0     0     0
#>      age |  10    22.6   5.146736    17    33
#>      lwt |  10   123.8   25.45061   103   182
#>     race |  10     1.7  0.9486833     1     3
#>    smoke |  10     0.5  0.5270463     0     1
#> ---------------------------------------------
#>      ptl |  10       0          0     0     0
#>       ht |  10       0          0     0     0
#>       ui |  10     0.3  0.4830459     0     1
#>      ftv |  10     0.9  0.9944289     0     3
#>      bwt |  10  2604.9   48.75209  2523  2665
#> ---------------------------------------------
```

## Options

Options are named arguments. Their order does not matter, and there is
no comma to forget:

``` r

births |>
  filter(smoke == 1, age < 25) |>
  summ(age, bwt, detail = TRUE)
#> 
#> age
#> ------------------------------------------------------
#>      Percentiles  Smallest
#>  1%           14        14
#>  5%           16        16
#> 10%           17        16      Obs                 48
#> 25%           18        17      Sum                948
#> 50%           20                Mean             19.75
#>                    Largest      Std. dev.     2.329277
#> 75%         21.5        23
#> 90%           23        24      Variance      5.425532
#> 95%           24        24      Skewness   -0.01020849
#> 99%           24        24      Kurtosis      2.515848
#> ------------------------------------------------------
#> 
#> bwt
#> ----------------------------------------------------
#>      Percentiles  Smallest
#>  1%         1790      1790
#>  5%         1928      1885
#> 10%         2084      1928      Obs               48
#> 25%       2331.5      1936      Sum           135035
#> 50%       2684.5                Mean        2813.229
#>                    Largest      Std. dev.   627.5775
#> 75%         3324      3756
#> 90%         3651      3856      Variance    393853.5
#> 95%         3856      3940      Skewness   0.3544284
#> 99%         4238      4238      Kurtosis    2.091976
#> ----------------------------------------------------
```

## Repeating for each group

Stata needs the data sorted before `by smoke:`.
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) does
not:

``` r

births |>
  group_by(smoke) |>
  summ(age, bwt)
#> 
#> -> smoke = 0
#> -----------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min   Max
#> -----------------------------------------------
#>      age | 115  23.42609   5.467706    14    45
#>      bwt | 115  3055.696   752.6566  1021  4990
#> -----------------------------------------------
#> 
#> -> smoke = 1
#> ----------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min   Max
#> ----------------------------------------------
#>      age |  74  22.94595   5.047424   14    35
#>      bwt |  74  2771.919   659.6349  709  4238
#> ----------------------------------------------
```

## How to read these results, and caveats

- Smokers’ babies average about 2,772 g against 2,945 g for all 189
  babies, so smoking goes with lower weight in this sample. This is a
  crude comparison; it ignores age, race and other differences between
  the groups.
- `slice(1:10)` takes the first ten rows, not a random sample. In
  `birthwt` the rows are ordered by birth weight within `low`, which is
  why `bwt` has an SD of only 49 g in those ten rows. Use
  [`slice_sample()`](https://dplyr.tidyverse.org/reference/slice.html)
  when you need a random sample.
- [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) drops
  rows silently. Check the `Obs` column after each filter.
- Always read the `Obs` column: a condition with a typo can leave zero
  rows.

Before you report any of these numbers, run the checklist in [Getting
help](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Reading a help page

Each help page starts with a usage line, the R counterpart of Stata’s
syntax diagram.
[`?summ`](https://myominnoo.github.io/mStats/reference/summ.md) shows:

``` r

summ(data, ..., detail = FALSE, separator = 5)
```

`data` comes first, `...` takes the variables, and everything with `=`
is an option with its default value.

------------------------------------------------------------------------

Next: [Working with subsets of
data](https://myominnoo.github.io/mStats/articles/subsetting.md). [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).

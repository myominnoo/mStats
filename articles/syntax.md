# How mStats commands are written

Stata commands share one shape:
`[by varlist:] command [varlist] [if exp] [in range] [, options]`.
mStats keeps the same parts but writes them the R way. This vignette
follows UCLA OARC’s module [An overview of Stata
syntax](https://stats.oarc.ucla.edu/stata/modules/an-overview-of-stata-syntax/).

``` r

library(mStats)
library(dplyr)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta")
```

| Stata part | In mStats |
|----|----|
| the data in memory | the first argument, usually piped in with `\|>` |
| `varlist` | bare column names, or tidyselect helpers |
| `if exp` | [`filter()`](https://dplyr.tidyverse.org/reference/filter.html) before the command |
| `in range` | [`slice()`](https://dplyr.tidyverse.org/reference/slice.html) before the command |
| `, options` | named arguments |
| `by varlist:` | [`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) before the command |

## The data and the variables

With no variables, a command covers every column, as in Stata:

``` r

summ(auto)
#> -----------------------------------------------------
#>     Variable | Obs       Mean  Std. dev.   Min    Max
#> -----------------------------------------------------
#>         make |   0                                   
#>        price |  74   6165.257   2949.496  3291  15906
#>          mpg |  74    21.2973   5.785503    12     41
#>        rep78 |  69   3.405797  0.9899323     1      5
#>     headroom |  74   2.993243  0.8459948   1.5      5
#> -----------------------------------------------------
#>        trunk |  74   13.75676   4.277404     5     23
#>       weight |  74   3019.459   777.1936  1760   4840
#>       length |  74   187.9324   22.26634   142    233
#>         turn |  74   39.64865   4.399354    31     51
#> displacement |  74   197.2973   91.83722    79    425
#> -----------------------------------------------------
#>   gear_ratio |  74   3.014865  0.4562871  2.19   3.89
#>      foreign |  74  0.2972973  0.4601885     0      1
#> -----------------------------------------------------
```

Name the variables you want:

``` r

summ(auto, mpg, price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  74   21.2973   5.785503    12     41
#>    price |  74  6165.257   2949.496  3291  15906
#> ------------------------------------------------
```

tidyselect helpers pick columns by pattern, which Stata does with
wildcards such as `t*`:

``` r

summ(auto, starts_with("t"))
#> ---------------------------------------------
#> Variable | Obs      Mean  Std. dev.  Min  Max
#> ---------------------------------------------
#>    trunk |  74  13.75676   4.277404    5   23
#>     turn |  74  39.64865   4.399354   31   51
#> ---------------------------------------------
summ(auto, price:weight)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>    price |  74  6165.257   2949.496  3291  15906
#>      mpg |  74   21.2973   5.785503    12     41
#>    rep78 |  69  3.405797  0.9899323     1      5
#> headroom |  74  2.993243  0.8459948   1.5      5
#>    trunk |  74  13.75676   4.277404     5     23
#> ------------------------------------------------
#>   weight |  74  3019.459   777.1936  1760   4840
#> ------------------------------------------------
```

## Subsets of rows

`if` becomes
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html).
Conditions separated by commas must all hold:

``` r

auto |>
  filter(foreign == 1) |>
  summ(mpg, price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  22  24.77273   6.611187    14     41
#>    price |  22  6384.682   2621.915  3748  12990
#> ------------------------------------------------

auto |>
  filter(foreign == 1, mpg < 30) |>
  summ(mpg, price)
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  17  21.94118   3.896643    14     28
#>    price |  17  6996.235   2674.552  3895  12990
#> ------------------------------------------------
```

`in 1/10` becomes `slice(1:10)`:

``` r

auto |>
  slice(1:10) |>
  summ()
#> --------------------------------------------------
#>     Variable | Obs    Mean  Std. dev.   Min    Max
#> --------------------------------------------------
#>         make |   0                                
#>        price |  10  5517.4   2063.518  3799  10372
#>          mpg |  10    19.5    3.27448    15     26
#>        rep78 |   8   3.125  0.3535534     3      4
#>     headroom |  10     3.3  0.7527727     2    4.5
#> --------------------------------------------------
#>        trunk |  10    14.7    3.88873    10     21
#>       weight |  10    3271   558.3796  2230   4080
#>       length |  10     194   19.32759   168    222
#>         turn |  10    40.2   3.259175    34     43
#> displacement |  10   223.9   71.77503   121    350
#> --------------------------------------------------
#>   gear_ratio |  10   2.907  0.3225264  2.41   3.58
#>      foreign |  10       0          0     0      0
#> --------------------------------------------------
```

## Options

Options are named arguments. Their order does not matter, and there is
no comma to forget:

``` r

auto |>
  filter(foreign == 1, mpg < 30) |>
  summ(mpg, price, detail = TRUE)
#> 
#> Mileage (mpg)
#> -----------------------------------------------------
#>      Percentiles  Smallest
#>  1%           14        14
#>  5%           14        17
#> 10%           17        17      Obs                17
#> 25%           18        18      Sum               373
#> 50%           23                Mean         21.94118
#>                    Largest      Std. dev.    3.896643
#> 75%           25        25
#> 90%           26        25      Variance     15.18382
#> 95%           28        26      Skewness   -0.4901235
#> 99%           28        28      Kurtosis     2.201759
#> -----------------------------------------------------
#> 
#> Price
#> ----------------------------------------------------
#>      Percentiles  Smallest
#>  1%         3895      3895
#>  5%         3895      4296
#> 10%         4296      4499      Obs               17
#> 25%         5079      4697      Sum           118936
#> 50%         6229                Mean        6996.235
#>                    Largest      Std. dev.   2674.552
#> 75%         8129      9690
#> 90%        11995      9735      Variance     7153229
#> 95%        12990     11995      Skewness   0.9818272
#> 99%        12990     12990      Kurtosis    2.930843
#> ----------------------------------------------------
```

## Repeating for each group

Stata needs the data sorted before `by foreign:`.
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) does
not:

``` r

auto |>
  group_by(foreign) |>
  summ(mpg, price)
#> 
#> -> foreign = 0
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  52  19.82692   4.743297    12     34
#>    price |  52  6072.423   3097.104  3291  15906
#> ------------------------------------------------
#> 
#> -> foreign = 1
#> ------------------------------------------------
#> Variable | Obs      Mean  Std. dev.   Min    Max
#> ------------------------------------------------
#>      mpg |  22  24.77273   6.611187    14     41
#>    price |  22  6384.682   2621.915  3748  12990
#> ------------------------------------------------
```

## Reading a help page

Each help page starts with a usage line, the R counterpart of Stata’s
syntax diagram.
[`?summ`](https://myominnoo.github.io/mStats/reference/summ.md) shows:

``` r

summ(data, ..., detail = FALSE, separator = 5)
```

`data` comes first, `...` takes the variables, and everything with `=`
is an option with its default value.

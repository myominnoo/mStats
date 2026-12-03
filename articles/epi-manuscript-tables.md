# Tables for a manuscript

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

The first table of most epidemiological papers describes the study
groups side by side. This lesson builds that table with
[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md),
adds statistics with
[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md),
reads it critically (a Table 1 often shows where a later analysis could
go wrong), and turns the result into a data frame ready for a word
processor. It follows chapter 27 of Chongsuvivatwong’s [*Analysis of
Epidemiological Data Using R and
Epicalc*](https://cran.r-project.org/doc/contrib/Epicalc_Book.pdf), with
original code and wording.

## The data

The same cancer follow-up data as in the [survival
lesson](https://myominnoo.github.io/mStats/articles/epi-survival.md):
`Compaq` (epiDisplay), 1064 patients treated in a public or a private
hospital, with age group, stage at diagnosis, socio-economic level,
follow-up time in years (`year`) and death (`status`). Load it with
`data(..., package = )` and do not attach epiDisplay, which would hide
mStats commands.

``` r

library(mStats)
library(dplyr)

data(Compaq, package = "epiDisplay")
compaq <- as_tibble(Compaq) |>
  mutate(died = as.integer(status == 1))
```

## Table 1 with `dtable()`

Group by the column variable (here the hospital) and list the variables
to describe. Categorical variables show counts and column percentages;
numeric ones show the mean and standard deviation. `test = TRUE` adds a
p-value for each row.

``` r

compaq |>
  group_by(hospital) |>
  dtable(agegr, stage, ses, year, died, factor = died, test = TRUE)
#> by hospital
#> -----------------------------------------------------------------------
#>               | Public hospital  Private hospital          Total   Test
#> -----------------------------------------------------------------------
#> N             |     781 (73.4%)       283 (26.6%)  1064 (100.0%)       
#> -----------------------------------------------------------------------
#> agegr         |                                                   0.000
#>   <40         |     200 (25.6%)        96 (33.9%)    296 (27.8%)       
#>   40-49       |     195 (25.0%)        90 (31.8%)    285 (26.8%)       
#>   50-59       |     194 (24.8%)        49 (17.3%)    243 (22.8%)       
#>   60+         |     192 (24.6%)        48 (17.0%)    240 (22.6%)       
#> stage         |                                                   0.000
#>   Stage 1     |     361 (46.2%)       169 (59.7%)    530 (49.8%)       
#>   Stage 2     |     313 (40.1%)        77 (27.2%)    390 (36.7%)       
#>   Stage 3     |      78 (10.0%)          3 (1.1%)      81 (7.6%)       
#>   Stage 4     |       29 (3.7%)        34 (12.0%)      63 (5.9%)       
#> ses           |                                                   0.004
#>   Rich        |     223 (28.6%)        56 (19.8%)    279 (26.2%)       
#>   High-middle |     272 (34.8%)       111 (39.2%)    383 (36.0%)       
#>   Poor-middle |     100 (12.8%)        54 (19.1%)    154 (14.5%)       
#>   Poor        |     186 (23.8%)        62 (21.9%)    248 (23.3%)       
#> year          |   4.529 (2.543)     5.521 (2.473)  4.793 (2.561)  0.000
#> died          |                                                   0.000
#>   0           |     458 (58.6%)       215 (76.0%)    673 (63.3%)       
#>   1           |     323 (41.4%)        68 (24.0%)    391 (36.7%)       
#> -----------------------------------------------------------------------
```

**How to read this.** The first row gives the group sizes. Under each
variable the columns are the percentage within each hospital (the column
percentage) and an overall column. The last column tests whether the
variable differs between hospitals: Pearson’s chi-squared for
categories, a one-way analysis of variance for the numeric `year`.
`factor = died` makes the 0/1 variable print as a category rather than a
mean.

The table shows a lot beyond the p-values:

- Private-hospital patients were younger and presented earlier: 60% were
  stage 1, against 46% in public hospitals.
- Stage 3 is almost absent in private hospitals (3 patients), which is
  why the stage estimates in the survival lesson were unstable.
- Deaths were fewer in private hospitals (24% against 41%), but
  follow-up was also longer on average, so the raw proportions do not
  compare like with like.

This is the real use of a Table 1: it shows how the groups differ before
any model is fitted, and so what an adjusted analysis has to deal with.

## Adding statistics with `table_stat()`

[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md)
gives any statistic for each category. Median follow-up by stage and
hospital, with counts:

``` r

compaq |>
  group_by(hospital) |>
  table_stat(stage, var = year, statistic = c("n", "median"))
#> Key: n, median
#> Columns: hospital
#> --------------------------------------------------
#>   stage | Public hospital  Private hospital  Total
#> --------------------------------------------------
#> Stage 1 |             361               169    530
#>         |           5.221             5.297  5.250
#> Stage 2 |             313                77    390
#>         |           5.116             5.228  5.136
#> Stage 3 |              78                 3     81
#>         |           0.880             2.172  0.939
#> Stage 4 |              29                34     63
#>         |           2.025             5.289  3.831
#> --------------------------------------------------
#>   Total |             781               283   1064
#>         |           5.136             5.283  5.169
#> --------------------------------------------------
```

The first line in each cell is the count and the second the median
follow-up (years). The cells with few patients (stage 3 in private
hospitals) have unreliable medians.

## From console to manuscript

A printed table is for you; a manuscript needs the numbers in a data
frame. Every mStats report keeps its numbers:
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the long form of a `dtable`.

``` r

table1 <- compaq |>
  group_by(hospital) |>
  dtable(agegr, stage, ses, factor = NULL)

head(as.data.frame(table1), 6)
#>   variable level           column   kind    n mean sd   percent
#> 1        N        Public hospital sample  781   NA NA  73.40226
#> 2        N       Private hospital sample  283   NA NA  26.59774
#> 3        N                  Total sample 1064   NA NA 100.00000
#> 4    agegr   <40  Public hospital factor  200   NA NA  25.60819
#> 5    agegr 40-49  Public hospital factor  195   NA NA  24.96799
#> 6    agegr 50-59  Public hospital factor  194   NA NA  24.83995
```

The columns give the variable, level, hospital column, kind of row,
count and percentage. From here, reshape to your layout with ordinary
tidyverse code, for example one column per hospital with the count and
percentage already combined:

``` r

as.data.frame(table1) |>
  filter(kind == "factor") |>
  mutate(cell = sprintf("%d (%.1f%%)", n, percent)) |>
  select(variable, level, column, cell) |>
  tidyr::pivot_wider(names_from = column, values_from = cell) |>
  head(8)
#> # A tibble: 8 × 5
#>   variable level   `Public hospital` `Private hospital` Total      
#>   <chr>    <chr>   <chr>             <chr>              <chr>      
#> 1 agegr    <40     200 (25.6%)       96 (33.9%)         296 (27.8%)
#> 2 agegr    40-49   195 (25.0%)       90 (31.8%)         285 (26.8%)
#> 3 agegr    50-59   194 (24.8%)       49 (17.3%)         243 (22.8%)
#> 4 agegr    60+     192 (24.6%)       48 (17.0%)         240 (22.6%)
#> 5 stage    Stage 1 361 (46.2%)       169 (59.7%)        530 (49.8%)
#> 6 stage    Stage 2 313 (40.1%)       77 (27.2%)         390 (36.7%)
#> 7 stage    Stage 3 78 (10.0%)        3 (1.1%)           81 (7.6%)  
#> 8 stage    Stage 4 29 (3.7%)         34 (12.0%)         63 (5.9%)
```

[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) turns any
data frame into a table that renders in HTML, PDF or Word when you knit
an R Markdown document:

``` r

as.data.frame(table1) |>
  filter(variable == "stage", column != "Total") |>
  mutate(cell = sprintf("%d (%.1f%%)", n, percent)) |>
  select(level, column, cell) |>
  tidyr::pivot_wider(names_from = column, values_from = cell) |>
  knitr::kable(col.names = c("Stage", "Public hospital", "Private hospital"))
```

| Stage   | Public hospital | Private hospital |
|:--------|:----------------|:-----------------|
| Stage 1 | 361 (46.2%)     | 169 (59.7%)      |
| Stage 2 | 313 (40.1%)     | 77 (27.2%)       |
| Stage 3 | 78 (10.0%)      | 3 (1.1%)         |
| Stage 4 | 29 (3.7%)       | 34 (12.0%)       |

For Word documents or journal templates, packages such as flextable or
gt take the same data frame and handle fonts, borders and spacing.
Writing the data frame to a file with
[`write.csv()`](https://rdrr.io/r/utils/write.table.html) also works if
you format the table in a spreadsheet.

## Caveats and what to do

- **A p-value in Table 1 is of limited use.** In observational data the
  groups differ for reasons that tests cannot fix, and with large
  samples trivial differences are “significant”. Report the sizes of
  differences (percentages, means), and consider leaving out the test
  column, as many journals now ask.
- **Column percentages answer one question.** They show the make-up of
  each group. To compare outcome rates (deaths per hospital) use row
  percentages, or an attack or incidence rate, and say which you used.
- **Do not describe skewed variables by mean and standard deviation.**
  Follow-up time and costs are usually better summarised by the median
  and range. Choose the statistic with
  [`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md).
- **Small cells.** A percentage of three patients (1.1%) looks as
  precise as one of
  300. Always show counts, and consider combining categories.
- **Missing data.**
  [`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
  reports on what is there. Count missing values separately and say how
  many people each row is based on.
- **Reproducibility.** Build tables in code, not by pasting numbers.
  When the data change, re-knitting updates every figure.

## Quick reference

| Task | mStats |
|----|----|
| Table 1 by group | `group_by(g) \|> dtable(x1, x2, test = TRUE)` |
| Show 0/1 variable as a category | `factor = x` |
| Statistics for each category | `table_stat(data, row, var = y, statistic = c("n", "median"))` |
| Numbers as a data frame | `as.data.frame(table1)` |
| Render a table | `knitr::kable(df)` |

Next: [Sample size and
power](https://myominnoo.github.io/mStats/articles/epi-sample-size.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

# Combining data: appending and merging

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Stacking datasets on top of each other, and joining them side by side on
a key. This follows UCLA OARC’s module [Combining
data](https://stats.oarc.ucla.edu/stata/modules/combining-data/).

The examples use six babies from the `births` data in the Epi package
(births in a London hospital). To practise combining, the records are
split into pieces, as if they had arrived in separate files:

``` r

library(mStats)
library(dplyr)

data(births, package = "Epi")
six <- births |> as_tibble() |> slice(1:6)

batch_a <- six |> slice(1:3) |> select(id, bweight, gestwks)
batch_b <- six |> slice(4:6) |> select(id, bweight, gestwks)

# the same six births, with the mother's details in a file of their own,
# listed in a different order
mothers <- six |> select(id, matage, hyp) |> arrange(desc(id))
babies <- six |> select(id, bweight, gestwks, sex)

# one row per code, to turn hyp into words
hyp_labels <- tibble::tribble(
  ~hyp, ~hyp_label,
     0, "normal blood pressure",
     1, "hypertension"
)
```

## About the data and the methods

> **Data.** Six births from
> [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html) split into
> pieces, as if they had arrived in separate files: two batches of
> babies, a file of mothers’ details in a different order, and a small
> lookup table that turns the hypertension code into words.
>
> **Methods.**
> [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
> stacks data frames.
> [`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
> and friends match rows on a key (`id`). Joins differ in which
> unmatched rows they keep;
> [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
> shows the rows that do not match.

## Appending: one dataset under another

[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
stacks data frames. Naming them with `.id` adds a column that says where
each row came from, so there is no need to add a marker to each file
first, as the UCLA module does:

``` r

all_babies <- bind_rows(a = batch_a, b = batch_b, .id = "batch")
all_babies
#> # A tibble: 6 × 4
#>   batch    id bweight gestwks
#>   <chr> <dbl>   <dbl>   <dbl>
#> 1 a         1    2974    38.5
#> 2 a         2    3270    NA  
#> 3 a         3    2620    38.2
#> 4 b         4    3751    39.8
#> 5 b         5    3200    38.9
#> 6 b         6    3673    41.0
```

mStats’s
[`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md)
behaves like Stata’s `append`, numbering the sources from 0:

``` r

append_data(batch_a, batch_b, generate = "source")
#> # A tibble: 6 × 4
#>      id bweight gestwks source
#>   <dbl>   <dbl>   <dbl>  <int>
#> 1     1    2974    38.5      0
#> 2     2    3270    NA        0
#> 3     3    2620    38.2      0
#> 4     4    3751    39.8      1
#> 5     5    3200    38.9      1
#> 6     6    3673    41.0      1
```

## One-to-one merge

Each baby has one mother’s record. Stata needs both files sorted on the
key first; R does not.
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
keeps every baby and adds the matching mother’s details:

``` r

left_join(babies, mothers, by = "id")
#> # A tibble: 6 × 6
#>      id bweight gestwks   sex matage   hyp
#>   <dbl>   <dbl>   <dbl> <dbl>  <dbl> <dbl>
#> 1     1    2974    38.5     2     34     0
#> 2     2    3270    NA       1     30     0
#> 3     3    2620    38.2     2     35     0
#> 4     4    3751    39.8     1     31     0
#> 5     5    3200    38.9     1     33     1
#> 6     6    3673    41.0     2     33     0
```

[`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md)
is mStats’s version of Stata’s `merge`. It adds a `_merge` column and
prints how many rows matched, so mismatches are hard to miss. The `type`
argument says which side must be unique, and it stops with an error if
that is not true:

``` r

merge_data(babies, mothers, by = id, type = "1:1")
#> not matched, from data           0
#> not matched, from using          0
#> matched                          6
#> # A tibble: 6 × 7
#>      id bweight gestwks   sex matage   hyp `_merge`
#>   <dbl>   <dbl>   <dbl> <dbl>  <dbl> <dbl>    <int>
#> 1     1    2974    38.5     2     34     0        3
#> 2     2    3270    NA       1     30     0        3
#> 3     3    2620    38.2     2     35     0        3
#> 4     4    3751    39.8     1     31     0        3
#> 5     5    3200    38.9     1     33     1        3
#> 6     6    3673    41.0     2     33     0        3
```

## One-to-many merge

A lookup table has one row per code, while the births have many rows
with the same code. Joining the lookup onto the births repeats each
lookup row for every baby that has it:

``` r

left_join(mothers, hyp_labels, by = "hyp")
#> # A tibble: 6 × 4
#>      id matage   hyp hyp_label            
#>   <dbl>  <dbl> <dbl> <chr>                
#> 1     6     33     0 normal blood pressure
#> 2     5     33     1 hypertension         
#> 3     4     31     0 normal blood pressure
#> 4     3     35     0 normal blood pressure
#> 5     2     30     0 normal blood pressure
#> 6     1     34     0 normal blood pressure

merge_data(hyp_labels, mothers, by = hyp, type = "1:m")
#> not matched, from data           0
#> not matched, from using          0
#> matched                          6
#> # A tibble: 6 × 5
#>     hyp hyp_label                id matage `_merge`
#>   <dbl> <chr>                 <dbl>  <dbl>    <int>
#> 1     0 normal blood pressure     6     33        3
#> 2     0 normal blood pressure     4     31        3
#> 3     0 normal blood pressure     3     35        3
#> 4     0 normal blood pressure     2     30        3
#> 5     0 normal blood pressure     1     34        3
#> 6     1 hypertension              5     33        3
```

dplyr checks this too: `relationship = "one-to-many"` makes
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
stop if a key repeats on the wrong side.

## Finding rows that do not match

Stata reports unmatched rows in `_merge`. In dplyr,
[`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
lists the rows of the first data frame with no partner in the second.
Here the record for baby 3 is left out of the mothers’ file, so that
baby has no match:

``` r

anti_join(babies, filter(mothers, id != 3), by = "id")
#> # A tibble: 1 × 4
#>      id bweight gestwks   sex
#>   <dbl>   <dbl>   <dbl> <dbl>
#> 1     3    2620    38.2     2
```

## How to read these results, and caveats

- **Check the key before joining.** Duplicate keys multiply rows. Count
  rows before and after a join;
  [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
  shows what failed to match.
- **Left, inner and full joins keep different rows.** A
  [`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
  keeps every row of the first table; an
  [`inner_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
  drops unmatched rows silently.
- **Stata’s `_merge` variable** has no automatic twin. Use
  [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
  or
  [`full_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html)
  with an indicator column to see unmatched rows.
- **Column clashes.** Columns with the same name in both tables get `.x`
  and `.y` suffixes; rename or select first.
- **Key type must match** (number against text), or nothing matches.
  Check with [`class()`](https://rdrr.io/r/base/class.html).

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | R |
|----|----|
| `append using batch_b` | `bind_rows(batch_a, batch_b)` |
| `gen batch = "a"` before appending | `bind_rows(a = batch_a, b = batch_b, .id = "batch")` |
| `merge 1:1 id using mothers` | `left_join(babies, mothers, by = "id")` or `merge_data(babies, mothers, by = id)` |
| `merge 1:m hyp using mothers` | `merge_data(hyp_labels, mothers, by = hyp, type = "1:m")` |
| `tab _merge` | `tab(merged, "_merge")`, or [`anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html) for the misses |
| `sort id` before merging | not needed |

------------------------------------------------------------------------

Next: [Reshaping data from wide to
long](https://myominnoo.github.io/mStats/articles/reshaping-wide-to-long.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

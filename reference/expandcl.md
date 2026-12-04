# Expand Whole Clusters

Duplicate clusters of rows a requested number of times and create an
identifier for each resulting cluster copy.

## Usage

``` r
expandcl(data, times, cluster, generate = "cluster_copy")
```

## Arguments

- data:

  A data frame.

- times:

  A numeric constant or an expression yielding one count per row.

- cluster:

  One or more columns that identify clusters.

- generate:

  Name of the new cluster-copy identifier column.

## Value

A data frame with each cluster repeated the requested number of times
and a new integer identifier that distinguishes every copied cluster.

## Details

The count must be constant within each cluster and is rounded to the
nearest integer. Counts below one and missing counts are treated as one,
so no original cluster is removed. The returned rows are ordered by the
order in which cluster values first appear; rows within each copy retain
their input order.

## Examples

``` r
d <- data.frame(cluster = c(1, 1, 2, 2), x = 1:4, copies = c(2, 2, 1, 1))
expandcl(d, copies, cluster)
#>   cluster x copies cluster_copy
#> 1       1 1      2            1
#> 2       1 2      2            1
#> 3       1 1      2            2
#> 4       1 2      2            2
#> 5       2 3      1            3
#> 6       2 4      1            3
```

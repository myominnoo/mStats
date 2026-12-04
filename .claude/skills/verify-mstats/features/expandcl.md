# Cluster expansion

Duplicate every row in a cluster together, while assigning a unique ID to each
copied cluster.

## How to get to it (user POV)

- `expandcl(data, times, cluster, generate)` accepts a count or row-level count
  expression and one or more cluster columns.
- Counts must be constant within cluster; they are rounded to integers.
- Counts below one and missing counts retain one copy of the original cluster.

## Driving it with verify.R

The journey checks that the example rows stay together and each cluster copy
gets a unique generated ID.

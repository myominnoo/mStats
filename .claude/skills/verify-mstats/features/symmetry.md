# Paired-category symmetry

Compare two measurements of the same categorical outcome with Bowker's test
of symmetry and the Stuart-Maxwell test of marginal homogeneity.

## How to get to it (user POV)

- `symmetry(data, before, after)` accepts one column for each measurement.
- Incomplete pairs are excluded and reported.
- The output includes the paired-category table, both asymptotic tests, and
  their degrees of freedom and p-values.

## Scope

- Category levels are aligned across the two columns.
- Exact symmetry, Bickenböller, diagonal restrictions, trend tests, and
  frequency weights are not implemented.

## Driving it with verify.R

The Stata manual's 3-category opinion example is checked in `drive.R`; its
Bowker statistic is independently checked against the cell formula.

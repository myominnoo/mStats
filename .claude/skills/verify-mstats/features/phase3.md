# Epidemiology

Stata's epitab and standardization commands.

## Sub-features

- `cs-immediate`, `cc-stratified`, `tabodds`

## How to get to it (user POV)

- `ir`, `cs`, `cc`, `mcc`, immediate forms, `tabodds`, `mhodds`, `dstdize`, `istdize`.

## Driving it with verify.R

Preconditions: baseline.

- `cc-stratified` must show stratum, crude and M-H combined rows.

## Gotchas

- Frequency weights go in `weight`.
- Exact limits differ from Stata after about 5 digits.

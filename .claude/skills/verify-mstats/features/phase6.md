# Survival analysis

Declared survival data and its commands.

## Sub-features

- `sts-list`, `sts-test`, `strate`, `stcox`, `streg`

## How to get to it (user POV)

- `stset`, `stsplit`, `sts_list`, `sts_test`, `sts_graph`, `strate`, `stcox`, `streg`.

## Driving it with verify.R

Preconditions: baseline.

- `sts-graph.png` in the run folder must show two curves.

## Gotchas

- Breslow ties by default, as Stata.
- No frailty or ancillary models.

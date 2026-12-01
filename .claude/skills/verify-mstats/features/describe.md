# describe

`describe()` reports the number of observations and variables in a data frame,
and each variable's storage type, count of value labels and variable label. It
follows [Stata's `describe`](https://www.stata.com/help.cgi?describe) for data
in memory.

## Sub-features

- `describe-all`: header and table for every variable.
- `describe-varlist`: table for named variables, in the order asked, no header.
- `describe-short`: header only (`short = TRUE`).
- `describe-simple`: names only, down columns (`simple = TRUE`).
- `describe-numbers`: positions shown, names cut to 8 (`numbers = TRUE`).
- `describe-labels`: dataset, variable and value labels.
- `describe-fullnames`: names longer than 15 kept whole (`fullnames = TRUE`).

## How to get to it (user POV)

- `describe(data)`
- `describe(data, var1, "var2")`
- `data |> describe()`

## Driving it with verify.R

Preconditions: none beyond the baseline.

- Run `verify.R quick`. Each ID above is a `## <id>` block in `drive.log`.
- `describe-all` must list `airquality`'s 6 variables with 153 observations.
- `describe-varlist` must list `Species` before `Sepal.Length`.
- `describe-labels` must show `Pilot cohort`, type `str4` and 2 value labels.

## Gotchas

- Not in scope: `describe using`, `replace`, sort order, display formats,
  variable ranges and wildcards.
- Storage types are R's (`double`, `int`), not Stata's (`byte`, `float`).
- Stata names a value label; R labels have no name, so a count is shown.
- Abbreviation and layout follow general knowledge of Stata, not captured Stata
  output.
- `psych` and `Hmisc` also export `describe`; whichever loads last masks the
  others.
- Selecting a variable through an R variable (`v <- "mpg"`) is not supported.

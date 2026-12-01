# codebook

`codebook()` reports what each variable contains: type, range, units, unique
and missing values, then statistics, a tabulation or examples. It follows
[Stata's `codebook`](https://www.stata.com/help.cgi?codebook).

## Sub-features

- `codebook-detail`: continuous and tabulated reports.
- `codebook-labels`: dataset header, variable and value labels.
- `codebook-compact`: one line per variable.
- `codebook-select`: tidyselect helpers choose variables.
- `codebook-types`: strings and dates.
- `codebook-problems`: potential problems by kind.
- `codebook-groups`: grouped data, reported group by group.

## How to get to it (user POV)

- `codebook(data)`
- `codebook(data, var1, starts_with("x"))`
- `data |> dplyr::group_by(g) |> codebook()`
- `codebook(data)$variables` or `as.data.frame(codebook(data))`

## Driving it with verify.R

Preconditions: `dplyr` installed, for grouped data.

- Run `verify.R quick`. Each ID above is a `## <id>` block in `drive.log`.
- `codebook-detail` must show Ozone with 37/153 missing.
- `codebook-compact` must list the five `iris` variables.
- `codebook-problems` must flag `flag` as constant and `site` for blanks.
- `codebook-groups` must show `-> am = 0` and `-> am = 1`.

## Gotchas

- Not in scope: `all`, `notes`, `mv`, `detail`, `dots`, `languages()`. Stata's
  `if` and `in` are done by filtering the data first.
- Layout follows general knowledge of Stata, not captured Stata output.
- Percentiles are `quantile(type = 2)`; do not compare with R's default type 7.
- Empty strings count as missing.
- `dplyr` and `tidyselect` also export the selection helpers; they are the same
  functions.
- Tagged missing values (`.a` to `.z`) from `haven` are counted as plain
  missing; untested with real `haven` data.

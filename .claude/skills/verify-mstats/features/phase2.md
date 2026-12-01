# Managing data

Stata's `egen`, `recode`, `label`, `encode`/`decode`, `duplicates`, `merge`,
`append`, `collapse` and `reshape`. These return data frames, except the
`duplicates` reports.

## Sub-features

- `egen`, `recode`, `label`, `encode-decode`
- `duplicates`, `merge`, `append`, `collapse`
- `reshape-long`, `reshape-wide`

## How to get to it (user POV)

- `egen`, `recode_vars`, `label_data`, `label_variable`, `label_define`,
  `label_values`, `encode`, `decode`, `duplicates`, `merge_data`,
  `append_data`, `collapse_data`, `reshape_long`, `reshape_wide`.

## Driving it with verify.R

Preconditions: baseline.

- Run `verify.R quick`. Each ID is a `## <id>` block in `drive.log`.
- `merge` must print a match summary and give 5 rows.
- `reshape-wide` must return the original `v1` and `v2`.

## Gotchas

- Names differ where Stata's clash with R: `recode_vars`, `label_*`,
  `merge_data`, `append_data`, `collapse_data`, `reshape_long/wide`.
- Absent and unlabelled text is `NA`; Stata uses an empty string.
- `merge_data` keeps row order and does not support `m:m`.
- No weights, `if`/`in`, or reversing a reshape without arguments.
- Not every egen function is covered (for example `ends`, `fill`, `mad`,
  `mdev`, `diff`, `rowpctile`).

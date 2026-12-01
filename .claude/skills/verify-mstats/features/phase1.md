# Exploring data: summ, inspect, count_obs, list_obs, tab, tabstat

Stata's `summarize`, `inspect`, `count`, `list`, `tabulate` and `tabstat`.
Each returns a report object; `$table` or `as.data.frame()` gives the numbers.

## Sub-features

- `summ`, `summ-detail`
- `inspect`
- `count`
- `list`
- `tab-oneway`, `tab-twoway`
- `tabstat`

## How to get to it (user POV)

- Call the function with a data frame first, or pipe into it.
- Group with `dplyr::group_by()` for Stata's `bysort`.

## Driving it with verify.R

Preconditions: baseline.

- Run `verify.R quick`. Each ID is a `## <id>` block in `drive.log`.
- `tab-twoway` must show `Pearson chi2(2)` and `Fisher's exact`.
- `tabstat` must end with a `Total` section.

## Gotchas

- Names differ where Stata's clash with R: `summ`, `tab`, `count_obs`,
  `list_obs`.
- No weights. `tab` has no `gamma`, `taub`, `tabi`, `tab1` or `tab2`.
- `count_obs` treats `NA` comparisons as false; Stata treats `.` as large.
- Factors are not summarised by `summ` or `tabstat`.
- Layouts are not compared with real Stata output.

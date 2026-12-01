# Walk-through guides

Side-by-side examples: a Stata command, the mStats code that does the same, its
output, and a comparison with the numbers printed by the source tutorial.

This is a pilot with one page.

| Guide | Follows |
|---|---|
| [Describing data](html/descriptive.html) | [UCLA OARC: Descriptive information and statistics](https://stats.oarc.ucla.edu/stata/modules/descriptive-information-and-statistics/) |

Open the HTML file in a browser. To rebuild, from the repository root:

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" guides/build.R
```

The build needs `haven` and the packages mStats imports. It downloads the data
into `benchmarks/cache/` if needed, checks it against the recorded checksum,
runs every example against the current source and stops with an error if a
compared value differs.

## Adding a page

1. Add `pages/<name>.R`, modelled on `pages/descriptive.R`: a `page` list and a
   list of `steps`.
2. For each step give the Stata command, the R code and the values to compare,
   typed as the source prints them. The code leaves its result in `x` or `y`.
3. Set `gap` where mStats has no equivalent, and show the closest way to get
   the same result.
4. If the data file is new, add it to `benchmarks/make-sources.R` first.

Write explanations in our own words and link to the source. Do not copy the
tutorial's text, output blocks or data into the repository. Stata is not run:
the comparison is with what the source page shows.

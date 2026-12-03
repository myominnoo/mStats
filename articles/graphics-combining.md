# Graphics: combining plots

Panels by group, several layers in one plot, and several plots side by
side. This follows UCLA OARC’s module [Combining twoway
scatterplots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway-scatter-combine/).

``` r

library(mStats)
library(dplyr)
library(ggplot2)

hsb2 <- haven::read_dta("https://stats.oarc.ucla.edu/stat/stata/notes/hsb2.dta") |>
  mutate(gender = haven::as_factor(female), ses = haven::as_factor(ses))
```

## A panel for each group

Stata’s `by(female)` becomes
[`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).
Two grouping variables in a grid use
[`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html),
rows first:

``` r

scores <- ggplot(hsb2, aes(write, read)) + geom_point()

scores + facet_wrap(vars(gender))
```

![](graphics-combining_files/figure-html/facets-1.png)

``` r

scores + facet_grid(rows = vars(gender), cols = vars(ses))
```

![](graphics-combining_files/figure-html/facets-2.png)

## Points and a fitted line

Each layer is added with `+`. Facets apply to every layer:

``` r

scores +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  facet_grid(rows = vars(ses), cols = vars(gender)) +
  labs(y = "Reading score")
```

![](graphics-combining_files/figure-html/fit-1.png)

To see how much one student moves the line, fit it with and without
them. Each layer can take its own data:

``` r

group <- filter(hsb2, gender == "female", ses == "high")

ggplot(group, aes(write, read)) +
  geom_point() +
  geom_text(aes(label = id), vjust = -0.7, size = 3) +
  geom_smooth(aes(colour = "All students"), method = "lm",
              formula = y ~ x, se = FALSE) +
  geom_smooth(aes(colour = "Without student 51"), data = filter(group, id != 51),
              method = "lm", formula = y ~ x, se = FALSE) +
  labs(colour = NULL)
```

![](graphics-combining_files/figure-html/outlier-1.png)

## Two outcomes in one plot

In Stata you add a `scatter` for each variable. The tidy way is to
reshape the two scores into one column, with a second column naming the
subject. Then a single `colour` mapping colours the points, the lines
and the legend together:

``` r

hsb2 |>
  tidyr::pivot_longer(c(read, math), names_to = "subject",
                      values_to = "score") |>
  ggplot(aes(write, score, colour = subject)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
```

![](graphics-combining_files/figure-html/long-1.png)

## One variable, two groups

Stata’s `separate write, by(female)` splits a variable in two so each
can be plotted. In ggplot2, mapping `colour` to the group does the same
with no new variables:

``` r

ggplot(hsb2, aes(read, write, colour = gender)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(y = "Writing score", colour = NULL)
```

![](graphics-combining_files/figure-html/groups-1.png)

## Several plots on one page

`graph combine` puts finished graphs side by side. Here is a regression
of reading on writing, then two diagnostic plots built from it:

``` r

fit <- regress(hsb2, read, write)
model <- lm(read ~ write, data = hsb2)

diagnostics <- tibble::tibble(fitted = fitted(model),
                              residual = resid(model),
                              leverage = hatvalues(model))
```

The [patchwork](https://patchwork.data-imaginist.com/) package combines
plots with `+` and `/`. Without it,
[`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
on long data is often enough. Base R’s `par(mfrow = )` works for base
graphics:

``` r

plots <- list(
  ggplot(hsb2, aes(write, read)) + geom_point() +
    geom_smooth(method = "lm", formula = y ~ x),
  ggplot(diagnostics, aes(fitted, residual)) + geom_point() +
    geom_hline(yintercept = 0),
  ggplot(diagnostics, aes(residual^2 / sum(residual^2), leverage)) +
    geom_point() + labs(x = "Normalised residual squared")
)

if (requireNamespace("patchwork", quietly = TRUE)) {
  patchwork::wrap_plots(plots, ncol = 2)
} else {
  for (p in plots) print(p)
}
```

![](graphics-combining_files/figure-html/combine-1.png)

## Quick reference

| Stata | ggplot2 |
|----|----|
| `..., by(female)` | `+ facet_wrap(vars(female))` |
| `..., by(ses female)` | `+ facet_grid(rows = vars(ses), cols = vars(female))` |
| `(scatter y x) (lfit y x)` | `geom_point() + geom_smooth(method = "lm")` |
| `(scatter read write) (scatter math write)` | reshape long, then `aes(colour = subject)` |
| `separate write, by(female)` | `aes(colour = female)` |
| `legend(order(...) label(...))` | `labs(colour = ...)`, `scale_colour_*()` |
| `graph combine a b c` | `patchwork::wrap_plots(a, b, c)` |

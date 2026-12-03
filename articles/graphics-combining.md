# Graphics: combining plots

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Panels by group, several layers in one plot, and several plots side by
side. This follows UCLA OARC’s module [Combining twoway
scatterplots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway-scatter-combine/),
using the `births` data of the Epi package.

``` r

library(mStats)
library(dplyr)
library(ggplot2)

data(births, package = "Epi")
births <- births |>
  filter(!is.na(gestwks)) |>
  mutate(
    sex = factor(sex, levels = 1:2, labels = c("Male", "Female")),
    hyp = factor(hyp, levels = 0:1, labels = c("Normotensive", "Hypertensive"))
  )
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> the 490 births with a recorded gestation; sex and maternal
> hypertension are used as grouping variables.
>
> **Methods.** Panels by group
> ([`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html),
> [`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)),
> several layers and fitted lines in one plot, and several plots
> arranged on one page.

## A panel for each group

Stata’s `by(sex)` becomes
[`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).
Two grouping variables in a grid use
[`facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html),
rows first:

``` r

base <- ggplot(births, aes(gestwks, bweight)) + geom_point()

base + facet_wrap(vars(sex))
```

![](graphics-combining_files/figure-html/facets-1.png)

``` r

base + facet_grid(rows = vars(sex), cols = vars(hyp))
```

![](graphics-combining_files/figure-html/facets-2.png)

## Points and a fitted line

Each layer is added with `+`. Facets apply to every layer:

``` r

base +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  facet_grid(rows = vars(hyp), cols = vars(sex)) +
  labs(y = "Birth weight (g)")
```

![](graphics-combining_files/figure-html/fit-1.png)

To see how much one baby moves the line, fit it with and without them.
Here the baby with the shortest gestation among girls of hypertensive
mothers is set aside. Each layer can take its own data:

``` r

group <- filter(births, sex == "Female", hyp == "Hypertensive")
short <- group$id[which.min(group$gestwks)]

ggplot(group, aes(gestwks, bweight)) +
  geom_point() +
  geom_text(aes(label = id), vjust = -0.7, size = 3) +
  geom_smooth(aes(colour = "All babies"), method = "lm",
              formula = y ~ x, se = FALSE) +
  geom_smooth(aes(colour = paste("Without baby", short)),
              data = filter(group, id != short),
              method = "lm", formula = y ~ x, se = FALSE) +
  labs(colour = NULL)
```

![](graphics-combining_files/figure-html/outlier-1.png)

## Two outcomes in one plot

In Stata you add a `scatter` for each variable. The tidy way is to
reshape the two variables into one column, with a second column naming
which is which. Then a single `colour` mapping colours the points, the
lines and the legend together. Here, gestation and maternal age are both
plotted against birth weight:

``` r

births |>
  tidyr::pivot_longer(c(gestwks, matage), names_to = "measure",
                      values_to = "value") |>
  ggplot(aes(bweight, value, colour = measure)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
```

![](graphics-combining_files/figure-html/long-1.png)

## One variable, two groups

Stata’s `separate bweight, by(sex)` splits a variable in two so each can
be plotted. In ggplot2, mapping `colour` to the group does the same with
no new variables:

``` r

ggplot(births, aes(gestwks, bweight, colour = sex)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  labs(y = "Birth weight (g)", colour = NULL)
```

![](graphics-combining_files/figure-html/groups-1.png)

## Several plots on one page

`graph combine` puts finished graphs side by side. Here is a regression
of birth weight on gestation, then two diagnostic plots built from it:

``` r

fit <- regress(births, bweight, gestwks)
model <- lm(bweight ~ gestwks, data = births)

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
  ggplot(births, aes(gestwks, bweight)) + geom_point() +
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

## How to read these results, and caveats

- **A graph is a summary, not a test.** Patterns in a plot are
  descriptive; confirm them with an estimate and a confidence interval.
- **Overplotting.** With 490 points many overlap; use `alpha`, jitter or
  hexagonal bins when you cannot see the density.
- **Smoothers and fitted lines** show the trend in this sample; read the
  grey band as uncertainty and do not extend the line beyond the data.
- **Axes.** A bar chart should start at zero; a scatter plot need not.
  Say when an axis is cut or on a log scale.
- **Colour.** Do not rely on red and green alone; test the plot in
  greyscale or with a colour-blind-safe palette.
- **Missing values.** `ggplot2` removes rows with `NA` and warns; the
  plot then shows fewer points than the data have.
- **Panels share axes by default**, which makes groups comparable; free
  axes (`scales = "free"`) make comparison misleading.
- **Hypertensive mothers are few**, so a fitted line in that panel is
  uncertain; look at the band and the points.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | ggplot2 |
|----|----|
| `..., by(sex)` | `+ facet_wrap(vars(sex))` |
| `..., by(hyp sex)` | `+ facet_grid(rows = vars(hyp), cols = vars(sex))` |
| `(scatter y x) (lfit y x)` | `geom_point() + geom_smooth(method = "lm")` |
| `(scatter gestwks bweight) (scatter matage bweight)` | reshape long, then `aes(colour = subject)` |
| `separate bweight, by(sex)` | `aes(colour = sex)` |
| `legend(order(...) label(...))` | `labs(colour = ...)`, `scale_colour_*()` |
| `graph combine a b c` | `patchwork::wrap_plots(a, b, c)` |

------------------------------------------------------------------------

Next: [Graphics: titles, labels and
appearance](https://myominnoo.github.io/mStats/articles/graphics-options.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

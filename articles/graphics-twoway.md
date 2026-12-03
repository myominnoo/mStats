# Graphics: kinds of two-way plots

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Stata’s `twoway` family has one plot type per command. In ggplot2, each
is a layer (`geom_*()`) you add to a plot. This vignette shows the
ggplot2 layer for each plot in UCLA OARC’s module [Overview of twoway
plots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway/). Time
plots use the daily onsets of the 2013 H7N9 influenza outbreak in China
(from the outbreaks package). The fitted lines use the `births` data of
the Epi package.

``` r

library(dplyr)
library(ggplot2)

onsets <- outbreaks::fluH7N9_china_2013 |>
  filter(!is.na(date_of_onset)) |>
  count(date_of_onset, name = "cases") |>
  mutate(total = cumsum(cases))

data(births, package = "Epi")

epi <- ggplot(onsets, aes(date_of_onset, cases))
```

Saving the base plot as `epi` lets each example add only its own layer.

## About the data and the methods

> **Data.**
> [`outbreaks::fluH7N9_china_2013`](https://rdrr.io/pkg/outbreaks/man/fluH7N9_china_2013.html):
> onset dates of 136 cases of H7N9 influenza in China in 2013 (time
> plots), and [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html)
> (fitted lines).
>
> **Methods.** Each Stata `twoway` plot type is a `ggplot2` layer:
> points, lines, text, areas, bars, ranges and smooths. The daily counts
> are the number of cases with an onset on each date.

## Points and lines

``` r

epi + geom_point()
```

![](graphics-twoway_files/figure-html/points-1.png)

``` r

epi + geom_line()
```

![](graphics-twoway_files/figure-html/points-2.png)

``` r

epi + geom_line() + geom_point()    # Stata's connected
```

![](graphics-twoway_files/figure-html/points-3.png)

## Text at chosen points

Stata’s `scatteri` places markers or text at given coordinates. In
ggplot2,
[`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html)
does it:

``` r

low <- slice_min(onsets, cases, with_ties = FALSE)
high <- slice_max(onsets, cases, with_ties = FALSE)

epi +
  geom_point() +
  annotate("text", x = c(low$date_of_onset, high$date_of_onset),
           y = c(low$cases, high$cases),
           label = c(paste("Low", low$cases), paste("High", high$cases)),
           hjust = -0.1)
```

![](graphics-twoway_files/figure-html/annotate-1.png)

## Areas, bars, spikes and drop lines

These use the first 30 days with onsets.
[`slice()`](https://dplyr.tidyverse.org/reference/slice.html) takes them
without changing `onsets`:

``` r

first <- ggplot(slice(onsets, 1:30), aes(date_of_onset, cases))

first + geom_area()
```

![](graphics-twoway_files/figure-html/bars-1.png)

``` r

first + geom_col()
```

![](graphics-twoway_files/figure-html/bars-2.png)

``` r

first + geom_segment(aes(xend = date_of_onset, yend = 0))    # spike
```

![](graphics-twoway_files/figure-html/bars-3.png)

``` r

first + geom_point() +
  geom_segment(aes(xend = date_of_onset, yend = 0))          # dropline
```

![](graphics-twoway_files/figure-html/bars-4.png)

## Ranges

A range needs a low and a high value for each x. Here, the quickest and
slowest hospitalisation (days from onset) among cases with onsets in
each week:

``` r

delay <- outbreaks::fluH7N9_china_2013 |>
  filter(!is.na(date_of_onset), !is.na(date_of_hospitalisation)) |>
  mutate(week = as.Date(cut(date_of_onset, "week")),
         days = as.numeric(date_of_hospitalisation - date_of_onset)) |>
  group_by(week) |>
  summarise(low = min(days), high = max(days), .groups = "drop")

range <- ggplot(delay, aes(week, ymin = low, ymax = high))

range + geom_ribbon()                          # rarea
```

![](graphics-twoway_files/figure-html/ranges-1.png)

``` r

range + geom_linerange()                       # rspike
```

![](graphics-twoway_files/figure-html/ranges-2.png)

``` r

range + geom_errorbar()                        # rcap
```

![](graphics-twoway_files/figure-html/ranges-3.png)

``` r

range + geom_pointrange(aes(y = (low + high) / 2))
```

![](graphics-twoway_files/figure-html/ranges-4.png)

## Smooths and fits

[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)
gives the fitted lines that Stata draws with `lfit`, `qfit` and
`lowess`. Without `se = FALSE` it adds a confidence band, as the `ci`
versions do:

``` r

fits <- ggplot(births, aes(gestwks, bweight)) + geom_point(alpha = 0.4)

fits + geom_smooth(method = "lm", formula = y ~ x)              # lfitci
#> Warning: Removed 10 rows containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-twoway_files/figure-html/fits-1.png)

``` r

fits + geom_smooth(method = "lm", formula = y ~ poly(x, 2))     # qfitci
#> Warning: Removed 10 rows containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-twoway_files/figure-html/fits-2.png)

``` r

fits + geom_smooth(method = "loess", formula = y ~ x, se = FALSE)  # lowess
#> Warning: Removed 10 rows containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-twoway_files/figure-html/fits-3.png)

## Distributions and functions

``` r

ggplot(births, aes(bweight)) + geom_histogram(binwidth = 250)
```

![](graphics-twoway_files/figure-html/dist-1.png)

``` r

ggplot(births, aes(bweight)) + geom_density()
```

![](graphics-twoway_files/figure-html/dist-2.png)

``` r

ggplot() + geom_function(fun = dnorm) + xlim(-4, 4)
```

![](graphics-twoway_files/figure-html/dist-3.png)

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
- **Daily counts of a small outbreak are noisy.** Weekly counts or an
  epidemic curve
  ([`epi_curve()`](https://myominnoo.github.io/mStats/reference/epi_curve.md))
  show the shape better.
- **Reporting delay.** Onset dates of recent cases are incomplete, so
  the tail of the curve is too low.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | ggplot2 layer |
|----|----|
| `scatter` | [`geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html) |
| `line` | [`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html) |
| `connected` | `geom_line() + geom_point()` |
| `scatteri` | [`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html) |
| `area` | [`geom_area()`](https://ggplot2.tidyverse.org/reference/geom_ribbon.html) |
| `bar` | [`geom_col()`](https://ggplot2.tidyverse.org/reference/geom_bar.html) |
| `spike` | `geom_segment(aes(yend = 0))` |
| `rarea` | [`geom_ribbon()`](https://ggplot2.tidyverse.org/reference/geom_ribbon.html) |
| `rspike` | [`geom_linerange()`](https://ggplot2.tidyverse.org/reference/geom_linerange.html) |
| `rcap` | [`geom_errorbar()`](https://ggplot2.tidyverse.org/reference/geom_linerange.html) |
| `lfit`, `lfitci` | `geom_smooth(method = "lm")` |
| `qfit` | `geom_smooth(method = "lm", formula = y ~ poly(x, 2))` |
| `lowess` | `geom_smooth(method = "loess")` |
| `histogram` | [`geom_histogram()`](https://ggplot2.tidyverse.org/reference/geom_histogram.html) |
| `kdensity` | [`geom_density()`](https://ggplot2.tidyverse.org/reference/geom_density.html) |
| `function` | [`geom_function()`](https://ggplot2.tidyverse.org/reference/geom_function.html) |

------------------------------------------------------------------------

Next: [Graphics: scatter
plots](https://myominnoo.github.io/mStats/articles/graphics-scatter.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

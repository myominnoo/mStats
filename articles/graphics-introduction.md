# Graphics: an introduction

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

mStats does not draw general graphs. In R, the standard tool is
[ggplot2](https://ggplot2.tidyverse.org/), part of the tidyverse. This
vignette makes the graphs in UCLA OARC’s module [Introduction to graphs
in
Stata](https://stats.oarc.ucla.edu/stata/modules/graph8/intro/introduction-to-graphs-in-stata/).
The data are the `births` data of the Epi package: 500 singleton births
in a London hospital, with birth weight, weeks of gestation, whether the
birth was preterm, maternal age and the baby’s sex.

``` r

library(dplyr)
library(ggplot2)

data(births, package = "Epi")
births <- births |>
  mutate(
    sex = factor(sex, levels = 1:2, labels = c("Male", "Female")),
    preterm = factor(preterm, levels = 0:1, labels = c("Term", "Preterm"))
  )
```

Coded variables such as `sex` and `preterm` arrive as numbers.
[`factor()`](https://rdrr.io/r/base/factor.html) gives them labels so
the graphs show words.

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> 500 singleton births in a London hospital; birth weight, gestation
> (weeks), preterm status, maternal age and sex. Ten babies have no
> gestation.
>
> **Methods.** `ggplot2` builds a plot from data, a mapping of variables
> to aesthetics, and layers (`geom_*()`). Histograms, box plots, bar
> charts and scatter plots show the distribution and relationships.

## How a ggplot is built

Every ggplot has the same three parts: the data, a mapping of variables
to positions or colours with
[`aes()`](https://ggplot2.tidyverse.org/reference/aes.html), and one or
more layers (`geom_*()`) that draw them. Layers are added with `+`.

## Histograms

``` r

ggplot(births, aes(bweight)) +
  geom_histogram(binwidth = 250)
```

![](graphics-introduction_files/figure-html/hist-1.png)

For a variable with a few values, a bar chart of percentages matches
Stata’s `hist preterm, percent discrete`:

``` r

births |>
  filter(!is.na(preterm)) |>
  ggplot(aes(preterm)) +
  geom_bar(aes(y = after_stat(100 * count / sum(count)))) +
  labs(x = "Gestation", y = "Percent")
```

![](graphics-introduction_files/figure-html/discrete-1.png)

## Box plots

``` r

ggplot(births, aes(y = bweight)) +
  geom_boxplot()
```

![](graphics-introduction_files/figure-html/box-1.png)

Side by side by sex, as with `over(sex)`:

``` r

ggplot(births, aes(sex, bweight)) +
  geom_boxplot()
```

![](graphics-introduction_files/figure-html/box-over-1.png)

`outliers = FALSE` hides the outlying points, like `noout`:

``` r

ggplot(births, aes(sex, bweight)) +
  geom_boxplot(outliers = FALSE)
```

![](graphics-introduction_files/figure-html/box-noout-1.png)

In separate panels, as with `by(sex)`, use facets:

``` r

ggplot(births, aes(y = bweight)) +
  geom_boxplot() +
  facet_wrap(vars(sex))
```

![](graphics-introduction_files/figure-html/box-by-1.png)

## Bar chart instead of a pie

Pie charts are hard to read, and ggplot2 has no pie layer. A bar chart
shows the same shares more clearly:

``` r

births |>
  count(preterm) |>
  ggplot(aes(preterm, n)) +
  geom_col() +
  labs(x = "Gestation", y = "Babies", title = "Term and preterm births")
```

![](graphics-introduction_files/figure-html/bar-1.png)

## Scatter plots and fitted lines

``` r

ggplot(births, aes(gestwks, bweight)) +
  geom_point()
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-introduction_files/figure-html/scatter-1.png)

Add a straight-line fit with `geom_smooth(method = "lm")`. The shaded
band is the 95% confidence interval, as in Stata’s `lfitci`;
`se = FALSE` drops it, as in `lfit`:

``` r

ggplot(births, aes(gestwks, bweight)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
#> Warning: Removed 10 rows containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-introduction_files/figure-html/fit-1.png)

Label each point with the baby’s identity number. `check_overlap = TRUE`
skips labels that would collide. Only the first 60 babies are shown, to
keep the labels readable:

``` r

births |>
  filter(id <= 60) |>
  ggplot(aes(gestwks, bweight)) +
  geom_point() +
  geom_text(aes(label = id), size = 2.5, angle = 45, hjust = 0,
            check_overlap = TRUE)
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_point()`).
#> Warning: Removed 1 row containing missing values or values outside the scale range
#> (`geom_text()`).
```

![](graphics-introduction_files/figure-html/labels-1.png)

By sex, with confidence bands:

``` r

ggplot(births, aes(gestwks, bweight)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x) +
  facet_wrap(vars(sex))
#> Warning: Removed 10 rows containing non-finite outside the scale range
#> (`stat_smooth()`).
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-introduction_files/figure-html/fit-by-1.png)

## Scatterplot matrix

ggplot2 has no matrix layer. Base R’s
[`pairs()`](https://rdrr.io/r/graphics/pairs.html) draws one in a line:

``` r

pairs(births[c("bweight", "gestwks", "matage")])
```

![](graphics-introduction_files/figure-html/matrix-1.png)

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
- **Histograms** depend on bin width: try two widths before you describe
  the shape.
- **Box plots** hide the shape of the distribution and group sizes; add
  the points when groups are small.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata | ggplot2 |
|----|----|
| `histogram bweight` | `ggplot(births, aes(bweight)) + geom_histogram()` |
| `graph box bweight, over(sex)` | `ggplot(births, aes(sex, bweight)) + geom_boxplot()` |
| `..., by(sex)` | `+ facet_wrap(vars(sex))` |
| `scatter bweight gestwks` | `ggplot(births, aes(gestwks, bweight)) + geom_point()` |
| `lfit bweight gestwks` | `+ geom_smooth(method = "lm", se = FALSE)` |
| `lfitci bweight gestwks` | `+ geom_smooth(method = "lm")` |
| `mlabel(id)` | `+ geom_text(aes(label = id))` |
| `graph matrix bweight gestwks matage` | `pairs(births[c("bweight", "gestwks", "matage")])` |

------------------------------------------------------------------------

Next: [Graphics: kinds of two-way
plots](https://myominnoo.github.io/mStats/articles/graphics-twoway.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

# Graphics: scatter plots

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Controlling how the points, labels and connecting lines in a scatter
plot look. This follows UCLA OARC’s module [Twoway
scatterplots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway-scatter/),
using the `births` data of the Epi package (500 singleton births).

``` r

library(dplyr)
library(ggplot2)

data(births, package = "Epi")
births <- births |>
  filter(!is.na(gestwks)) |>
  mutate(sex = factor(sex, levels = 1:2, labels = c("Male", "Female")))
```

Ten babies have no recorded gestation, so they are dropped first.

``` r

ggplot(births, aes(gestwks, bweight)) +
  geom_point()
```

![](graphics-scatter_files/figure-html/basic-1.png)

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> the 490 of 500 births with a recorded gestation. Birth weight (grams)
> is plotted against gestation (weeks), by sex.
>
> **Methods.** Scatter plots with themes, jitter, marker shape and size,
> point labels and connecting lines. The plots show the relationship;
> they do not test it.

## Themes

Stata’s schemes set the overall look. ggplot2 calls them themes:

``` r

p <- ggplot(births, aes(gestwks, bweight)) + geom_point()

p + theme_minimal()
```

![](graphics-scatter_files/figure-html/themes-1.png)

``` r

p + theme_bw()
```

![](graphics-scatter_files/figure-html/themes-2.png)

## Jitter

Maternal age is a whole number of years, so many points sit on top of
each other.
[`geom_jitter()`](https://ggplot2.tidyverse.org/reference/geom_jitter.html)
moves each a little at random. Set the seed so the picture can be
reproduced:

``` r

set.seed(1)
ggplot(births, aes(matage, gestwks)) +
  geom_jitter(width = 0.3, height = 0.3)
```

![](graphics-scatter_files/figure-html/jitter-1.png)

## Marker shape, size and colour

Set a fixed look outside
[`aes()`](https://ggplot2.tidyverse.org/reference/aes.html). Shape 21 is
a circle with a separate outline (`colour`) and fill:

``` r

ggplot(births, aes(matage, gestwks)) +
  geom_point(shape = 15, size = 1, colour = "black")
```

![](graphics-scatter_files/figure-html/markers-1.png)

``` r


ggplot(births, aes(matage, gestwks)) +
  geom_point(shape = 21, fill = "red", colour = "black", stroke = 1)
```

![](graphics-scatter_files/figure-html/markers-2.png)

## Labelling points

Inside [`aes()`](https://ggplot2.tidyverse.org/reference/aes.html),
`label` names the variable to show. The UCLA module labels the first ten
babies:

``` r

first10 <- filter(births, id <= 10)

ggplot(first10, aes(gestwks, bweight, label = id)) +
  geom_point() +
  geom_text(vjust = -0.8, size = 5, colour = "red")
```

![](graphics-scatter_files/figure-html/labels-1.png)

Stata’s `mlabvposition()` sets each label’s position from a variable. In
ggplot2, compute the nudges in a column and map them:

``` r

first10 |>
  mutate(up = if_else(id == 5, -1, 1.6)) |>
  ggplot(aes(gestwks, bweight, label = sex)) +
  geom_point() +
  geom_text(aes(vjust = up), size = 3)
```

![](graphics-scatter_files/figure-html/label-pos-1.png)

## Connecting points

First compute the mean birth weight for each gestation in whole weeks;
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html) do
what Stata’s `egen mean(), by()` does here.
[`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
sorts by the x variable by itself, so the `sort` option has no
counterpart:

``` r

by_week <- births |>
  group_by(week = round(gestwks)) |>
  summarise(mean_bw = mean(bweight), sd_bw = sd(bweight))

ggplot(by_week, aes(week, mean_bw)) +
  geom_point() +
  geom_line(linewidth = 0.8, linetype = "dotted")
```

![](graphics-scatter_files/figure-html/connect-1.png)

Where a value is missing,
[`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
leaves a gap, as Stata’s `cmissing(n)` does. A week with only one baby
has no standard deviation:

``` r

ggplot(by_week, aes(week, sd_bw)) +
  geom_point() +
  geom_line()
```

![](graphics-scatter_files/figure-html/gaps-1.png)

[`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
draws in row order instead, if that is what you want.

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
- **Jitter** moves points slightly to reveal ties; it changes the
  picture, not the data, so say so in the caption.
- **Connecting lines** imply order: join points only when the x variable
  is a sequence such as time.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata option | ggplot2 |
|----|----|
| `scheme(s1mono)` | `+ theme_bw()` |
| `jitter(3)` | [`geom_jitter()`](https://ggplot2.tidyverse.org/reference/geom_jitter.html) |
| `msymbol(square)` | `geom_point(shape = 15)` |
| `msize(small)` | `geom_point(size = 1)` |
| `mcolor(black)` | `geom_point(colour = "black")` |
| `mfcolor(red) mlcolor(black)` | `geom_point(shape = 21, fill = "red", colour = "black")` |
| `mlabel(id)` | `aes(label = id) + geom_text()` |
| `mlabposition(12)` | `geom_text(vjust = -0.8)` |
| `connect(l) sort` | [`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html) |
| `clpattern(dot)` | `geom_line(linetype = "dotted")` |

------------------------------------------------------------------------

Next: [Graphics: combining
plots](https://myominnoo.github.io/mStats/articles/graphics-combining.md).
[All lessons](https://myominnoo.github.io/mStats/articles/learn.md).

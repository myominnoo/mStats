# Graphics: an introduction

mStats does not draw general graphs. In R, the standard tool is
[ggplot2](https://ggplot2.tidyverse.org/), part of the tidyverse. This
vignette makes the graphs in UCLA OARC’s module [Introduction to graphs
in
Stata](https://stats.oarc.ucla.edu/stata/modules/graph8/intro/introduction-to-graphs-in-stata/).

``` r

library(dplyr)
library(ggplot2)

auto <- haven::read_dta("https://www.stata-press.com/data/r19/auto.dta") |>
  mutate(origin = haven::as_factor(foreign))
```

Value-labelled variables such as `foreign` arrive as numbers.
`as_factor()` turns them into factors so the graphs show the labels.

## How a ggplot is built

Every ggplot has the same three parts: the data, a mapping of variables
to positions or colours with
[`aes()`](https://ggplot2.tidyverse.org/reference/aes.html), and one or
more layers (`geom_*()`) that draw them. Layers are added with `+`.

## Histograms

``` r

ggplot(auto, aes(mpg)) +
  geom_histogram(binwidth = 2)
```

![](graphics-introduction_files/figure-html/hist-1.png)

For a variable with a few values, a bar chart of percentages matches
Stata’s `hist rep78, percent discrete`:

``` r

auto |>
  filter(!is.na(rep78)) |>
  ggplot(aes(factor(rep78))) +
  geom_bar(aes(y = after_stat(100 * count / sum(count)))) +
  labs(x = "Repair record", y = "Percent")
```

![](graphics-introduction_files/figure-html/discrete-1.png)

## Box plots

``` r

ggplot(auto, aes(y = mpg)) +
  geom_boxplot()
```

![](graphics-introduction_files/figure-html/box-1.png)

Side by side by origin, as with `over(foreign)`:

``` r

ggplot(auto, aes(origin, mpg)) +
  geom_boxplot()
```

![](graphics-introduction_files/figure-html/box-over-1.png)

`outliers = FALSE` hides the outlying points, like `noout`:

``` r

ggplot(auto, aes(origin, mpg)) +
  geom_boxplot(outliers = FALSE)
```

![](graphics-introduction_files/figure-html/box-noout-1.png)

In separate panels, as with `by(foreign)`, use facets:

``` r

ggplot(auto, aes(y = mpg)) +
  geom_boxplot() +
  facet_wrap(vars(origin))
```

![](graphics-introduction_files/figure-html/box-by-1.png)

## Bar chart instead of a pie

Pie charts are hard to read, and ggplot2 has no pie layer. A bar chart
shows the same shares more clearly:

``` r

auto |>
  count(rep78) |>
  ggplot(aes(factor(rep78), n)) +
  geom_col() +
  labs(x = "Repair record", y = "Cars", title = "Repair Record 1978")
```

![](graphics-introduction_files/figure-html/bar-1.png)

## Scatter plots and fitted lines

``` r

ggplot(auto, aes(weight, mpg)) +
  geom_point()
```

![](graphics-introduction_files/figure-html/scatter-1.png)

Add a straight-line fit with `geom_smooth(method = "lm")`. The shaded
band is the 95% confidence interval, as in Stata’s `lfitci`;
`se = FALSE` drops it, as in `lfit`:

``` r

ggplot(auto, aes(weight, mpg)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE)
```

![](graphics-introduction_files/figure-html/fit-1.png)

Label each point with the car’s name. `check_overlap = TRUE` skips
labels that would collide:

``` r

ggplot(auto, aes(weight, mpg)) +
  geom_point() +
  geom_text(aes(label = make), size = 2.5, angle = 45, hjust = 0,
            check_overlap = TRUE)
```

![](graphics-introduction_files/figure-html/labels-1.png)

By origin, with confidence bands:

``` r

ggplot(auto, aes(weight, mpg)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x) +
  facet_wrap(vars(origin))
```

![](graphics-introduction_files/figure-html/fit-by-1.png)

## Scatterplot matrix

ggplot2 has no matrix layer. Base R’s
[`pairs()`](https://rdrr.io/r/graphics/pairs.html) draws one in a line:

``` r

pairs(auto[c("mpg", "weight", "price")])
```

![](graphics-introduction_files/figure-html/matrix-1.png)

## Quick reference

| Stata | ggplot2 |
|----|----|
| `histogram mpg` | `ggplot(auto, aes(mpg)) + geom_histogram()` |
| `graph box mpg, over(foreign)` | `ggplot(auto, aes(origin, mpg)) + geom_boxplot()` |
| `..., by(foreign)` | `+ facet_wrap(vars(origin))` |
| `scatter mpg weight` | `ggplot(auto, aes(weight, mpg)) + geom_point()` |
| `lfit mpg weight` | `+ geom_smooth(method = "lm", se = FALSE)` |
| `lfitci mpg weight` | `+ geom_smooth(method = "lm")` |
| `mlabel(make)` | `+ geom_text(aes(label = make))` |
| `graph matrix mpg weight price` | `pairs(auto[c("mpg", "weight", "price")])` |

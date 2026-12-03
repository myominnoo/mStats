# Graphics: scatter plots

Controlling how the points, labels and connecting lines in a scatter
plot look. This follows UCLA OARC’s module [Twoway
scatterplots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway-scatter/),
using the High School and Beyond test scores.

``` r

library(dplyr)
library(ggplot2)

hsb2 <- haven::read_dta("https://stats.oarc.ucla.edu/stat/stata/notes/hsb2.dta")
```

``` r

ggplot(hsb2, aes(write, read)) +
  geom_point()
```

![](graphics-scatter_files/figure-html/basic-1.png)

## Themes

Stata’s schemes set the overall look. ggplot2 calls them themes:

``` r

p <- ggplot(hsb2, aes(write, read)) + geom_point()

p + theme_minimal()
```

![](graphics-scatter_files/figure-html/themes-1.png)

``` r

p + theme_bw()
```

![](graphics-scatter_files/figure-html/themes-2.png)

## Jitter

Test scores are whole numbers, so many points sit on top of each other.
[`geom_jitter()`](https://ggplot2.tidyverse.org/reference/geom_jitter.html)
moves each a little at random. Set the seed so the picture can be
reproduced:

``` r

set.seed(1)
ggplot(hsb2, aes(read, write)) +
  geom_jitter(width = 1, height = 1)
```

![](graphics-scatter_files/figure-html/jitter-1.png)

## Marker shape, size and colour

Set a fixed look outside
[`aes()`](https://ggplot2.tidyverse.org/reference/aes.html). Shape 21 is
a circle with a separate outline (`colour`) and fill:

``` r

ggplot(hsb2, aes(read, write)) +
  geom_point(shape = 15, size = 1, colour = "black")
```

![](graphics-scatter_files/figure-html/markers-1.png)

``` r


ggplot(hsb2, aes(read, write)) +
  geom_point(shape = 21, fill = "red", colour = "black", stroke = 1)
```

![](graphics-scatter_files/figure-html/markers-2.png)

## Labelling points

Inside [`aes()`](https://ggplot2.tidyverse.org/reference/aes.html),
`label` names the variable to show. The UCLA module labels the first ten
students:

``` r

first10 <- filter(hsb2, id <= 10)

ggplot(first10, aes(write, read, label = id)) +
  geom_point() +
  geom_text(vjust = -0.8, size = 5, colour = "red")
```

![](graphics-scatter_files/figure-html/labels-1.png)

Stata’s `mlabvposition()` sets each label’s position from a variable. In
ggplot2, compute the nudges in a column and map them:

``` r

first10 |>
  mutate(up = if_else(id == 5, -1, 1.6)) |>
  ggplot(aes(write, read, label = haven::as_factor(ses))) +
  geom_point() +
  geom_text(aes(vjust = up), size = 3)
```

![](graphics-scatter_files/figure-html/label-pos-1.png)

## Connecting points

First compute the mean reading score for each writing score;
[`group_by()`](https://dplyr.tidyverse.org/reference/group_by.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html) do
what Stata’s `egen mean(), by()` does here.
[`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
sorts by the x variable by itself, so the `sort` option has no
counterpart:

``` r

by_write <- hsb2 |>
  group_by(write) |>
  summarise(mean_read = mean(read), sd_read = sd(read))

ggplot(by_write, aes(write, mean_read)) +
  geom_point() +
  geom_line(linewidth = 0.8, linetype = "dotted")
```

![](graphics-scatter_files/figure-html/connect-1.png)

Where a value is missing,
[`geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
leaves a gap, as Stata’s `cmissing(n)` does. A writing score with only
one student has no standard deviation:

``` r

ggplot(by_write, aes(write, sd_read)) +
  geom_point() +
  geom_line()
```

![](graphics-scatter_files/figure-html/gaps-1.png)

[`geom_path()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
draws in row order instead, if that is what you want.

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

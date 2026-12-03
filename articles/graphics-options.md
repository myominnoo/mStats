# Graphics: titles, labels and appearance

> **Review status:** 🤖✔ AI check passed (3 December 2026) · 👤⏳ human
> check pending

Titles, notes, axis labels, size and colours. This follows UCLA OARC’s
module [Common graph
options](https://stats.oarc.ucla.edu/stata/modules/graph8/gen-opts/),
using the `births` data of the Epi package.

``` r

library(ggplot2)

data(births, package = "Epi")
p <- ggplot(births, aes(gestwks, bweight)) + geom_point()
```

## About the data and the methods

> **Data.** [`Epi::births`](https://rdrr.io/pkg/Epi/man/births.html):
> birth weight (grams) against gestation (weeks) for 500 births; the
> same scatter plot is restyled throughout.
>
> **Methods.**
> [`labs()`](https://ggplot2.tidyverse.org/reference/labs.html) sets
> titles and axis labels,
> [`theme()`](https://ggplot2.tidyverse.org/reference/theme.html) sets
> text and background, and scale functions set axis ranges. These change
> presentation, not the data.

## Text: `labs()`

All the text around a plot is set with
[`labs()`](https://ggplot2.tidyverse.org/reference/labs.html). Stata’s
`note()` is the caption here, and `xtitle()` and `ytitle()` are `x` and
`y`:

``` r

p + labs(
  title = "Birth Weight and Gestation",
  subtitle = "500 Singleton Births",
  caption = "births data, Epi package",
  x = "Gestation (weeks)",
  y = "Birth weight (g)"
)
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/labs-1.png)

A title on two lines uses `\n`:

``` r

p + labs(title = "Birth Weight and Gestation\n500 Singleton Births")
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/two-lines-1.png)

## How the text looks: `theme()`

Where the text goes and how it looks is set with
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html) and
[`element_text()`](https://ggplot2.tidyverse.org/reference/element.html).
`hjust` moves a title left (0), to the centre (0.5) or right (1):

``` r

p +
  labs(title = "Birth Weight and Gestation") +
  theme(plot.title = element_text(colour = "black", size = 14, hjust = 0))
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/title-style-1.png)

A title in a coloured box uses `element_textbox()` from the ggtext
package. In plain ggplot2, a filled label does a similar job inside the
plot:

``` r

p + annotate("label", x = 28, y = 4000, label = "Birth weight and gestation",
             fill = "cyan", colour = "magenta")
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/boxed-1.png)

## Size and scale

The size of a saved graph is set when you save it, not in the plot. The
4 by 2 shape of Stata’s `xsize(4) ysize(2)` is:

``` r

ggsave("births.png", p, width = 4, height = 2)
```

Stata’s `scale(1.5)` enlarges every piece of text. In ggplot2, set the
base size of the theme:

``` r

p + theme_grey(base_size = 16)
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/scale-1.png)

## Background colours and borders

`plot.background` is the area around the plot, like Stata’s
`graphregion()`. `panel.background` is the plot area itself, like
`plotregion()`:

``` r

p +
  labs(title = "Birth Weight and Gestation") +
  theme(
    plot.background = element_rect(fill = "wheat", colour = "red",
                                   linewidth = 2),
    panel.background = element_rect(fill = "grey80", colour = "blue",
                                    linewidth = 1)
  )
#> Warning: Removed 10 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](graphics-options_files/figure-html/colours-1.png)

## How to read these results, and caveats

- **Label what matters:** a title that states the finding, axis labels
  with units, a caption with the source.
- **Fixed axis limits** with
  [`xlim()`](https://ggplot2.tidyverse.org/reference/lims.html)/[`ylim()`](https://ggplot2.tidyverse.org/reference/lims.html)
  remove the data outside them before any smoothing; use
  [`coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html)
  to zoom without dropping data.
- **Defaults are good defaults.** Heavy borders, backgrounds and
  gridlines reduce clarity; change them for a reason.
- **Size for the medium.** Test font sizes at the size the figure will
  be printed or shown.
- **Save the code, not only the picture,** so the plot can be
  regenerated when the data change.

Before you report anything, run the
[checklist](https://myominnoo.github.io/mStats/articles/getting-help.html#before-you-trust-this-result).

## Quick reference

| Stata option | ggplot2 |
|----|----|
| [`title()`](https://rdrr.io/r/graphics/title.html) | `labs(title = )` |
| `subtitle()` | `labs(subtitle = )` |
| `note()`, `caption()` | `labs(caption = )` |
| `xtitle()`, `ytitle()` | `labs(x = , y = )` |
| `title(, color() position())` | `theme(plot.title = element_text(colour = , hjust = ))` |
| `xsize(4) ysize(2)` | `ggsave(width = 4, height = 2)` |
| `scale(1.5)` | `theme_grey(base_size = 16)` |
| `graphregion(color())` | `theme(plot.background = element_rect(fill = ))` |
| `plotregion(fcolor())` | `theme(panel.background = element_rect(fill = ))` |

------------------------------------------------------------------------

That is the last lesson in the main path. [All
lessons](https://myominnoo.github.io/mStats/articles/learn.md).

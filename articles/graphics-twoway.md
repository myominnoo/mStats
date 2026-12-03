# Graphics: kinds of two-way plots

Stata’s `twoway` family has one plot type per command. In ggplot2, each
is a layer (`geom_*()`) you add to a plot. This vignette shows the
ggplot2 layer for each plot in UCLA OARC’s module [Overview of twoway
plots](https://stats.oarc.ucla.edu/stata/modules/graph8/twoway/).

``` r

library(dplyr)
library(ggplot2)

sp500 <- haven::read_dta("https://www.stata-press.com/data/r19/sp500.dta") |>
  mutate(date = as.Date(date, origin = "1960-01-01"))
hsb2 <- haven::read_dta("https://stats.oarc.ucla.edu/stat/stata/notes/hsb2.dta")

stocks <- ggplot(sp500, aes(date, close))
```

Stata counts dates in days from 1 January 1960, so the conversion to R’s
`Date` sets that origin. Saving the base plot as `stocks` lets each
example add only its own layer.

## Points and lines

``` r

stocks + geom_point()
```

![](graphics-twoway_files/figure-html/points-1.png)

``` r

stocks + geom_line()
```

![](graphics-twoway_files/figure-html/points-2.png)

``` r

stocks + geom_line() + geom_point()    # Stata's connected
```

![](graphics-twoway_files/figure-html/points-3.png)

## Text at chosen points

Stata’s `scatteri` places markers or text at given coordinates. In
ggplot2,
[`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html)
does it:

``` r

low <- slice_min(sp500, close)
high <- slice_max(sp500, close)

stocks +
  geom_point() +
  annotate("text", x = c(low$date, high$date), y = c(low$close, high$close),
           label = c(paste("Low", low$close), paste("High", high$close)),
           hjust = -0.1)
```

![](graphics-twoway_files/figure-html/annotate-1.png)

## Areas, bars, spikes and drop lines

These use the first 57 trading days, as in the UCLA module.
[`slice()`](https://dplyr.tidyverse.org/reference/slice.html) takes them
without changing `sp500`:

``` r

first <- ggplot(slice(sp500, 1:57), aes(date, close))

first + geom_area()
```

![](graphics-twoway_files/figure-html/bars-1.png)

``` r

first + geom_col()
```

![](graphics-twoway_files/figure-html/bars-2.png)

``` r

first + geom_segment(aes(xend = date, yend = 0))    # spike
```

![](graphics-twoway_files/figure-html/bars-3.png)

``` r

first + geom_point() + geom_segment(aes(xend = date, yend = 0))  # dropline
```

![](graphics-twoway_files/figure-html/bars-4.png)

## Ranges

High and low prices each day, drawn several ways:

``` r

range <- ggplot(slice(sp500, 1:57), aes(date, ymin = low, ymax = high))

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

With the school test scores, ggplot2’s
[`geom_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)
gives the fitted lines that Stata draws with `lfit`, `qfit` and
`lowess`. Without `se = FALSE` it adds a confidence band, as the `ci`
versions do:

``` r

scores <- ggplot(hsb2, aes(write, read)) + geom_point(alpha = 0.4)

scores + geom_smooth(method = "lm", formula = y ~ x)              # lfitci
```

![](graphics-twoway_files/figure-html/fits-1.png)

``` r

scores + geom_smooth(method = "lm", formula = y ~ poly(x, 2))     # qfitci
```

![](graphics-twoway_files/figure-html/fits-2.png)

``` r

scores + geom_smooth(method = "loess", formula = y ~ x, se = FALSE)  # lowess
```

![](graphics-twoway_files/figure-html/fits-3.png)

## Distributions and functions

``` r

ggplot(hsb2, aes(read)) + geom_histogram(binwidth = 5)
```

![](graphics-twoway_files/figure-html/dist-1.png)

``` r

ggplot(hsb2, aes(read)) + geom_density()
```

![](graphics-twoway_files/figure-html/dist-2.png)

``` r

ggplot() + geom_function(fun = dnorm) + xlim(-4, 4)
```

![](graphics-twoway_files/figure-html/dist-3.png)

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

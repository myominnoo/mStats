# Power and sample size

Modelled on Stata's `power twomeans`, `power twoproportions` and
`power cox`. Give the sample size to find the power, or the power to
find the smallest sample size that reaches it.

## Usage

``` r
power_twomeans(mean1, mean2, sd = 1, n = NULL, power = NULL, alpha = 0.05,
               ratio = 1, sided = 2)
power_twoproportions(p1, p2, n = NULL, power = NULL, alpha = 0.05,
                     ratio = 1, sided = 2)
power_cox(hr, events = NULL, power = NULL, alpha = 0.05, p_exposed = 0.5,
          prob_event = NULL, sided = 2)

# S3 method for class 'mstats_power'
print(x, ...)
```

## Arguments

- mean1,mean2:

  The two group means.

- sd:

  The common standard deviation.

- p1,p2:

  The two group proportions.

- hr:

  The hazard ratio to detect.

- n:

  Total sample size over both groups. Give this or `power`.

- events:

  Number of events, for `power_cox`.

- power:

  Target power.

- alpha:

  Significance level.

- ratio:

  Size of group 2 divided by size of group 1.

- sided:

  1 or 2 for a one- or two-sided test.

- p_exposed:

  Share of the sample in the exposed group.

- prob_event:

  Probability that a subject has the event during follow-up; with it,
  `power_cox` also reports the total sample size.

- x:

  A result object.

- ...:

  Not used.

## Details

`power_twomeans` uses the exact noncentral t distribution for a
two-sample t test with equal variances. `power_twoproportions` uses the
normal approximation for Pearson's chi-squared test with the null
variance from the pooled proportion. `power_cox` uses Schoenfeld's
formula: the number of events needed depends on the hazard ratio, the
share exposed and the significance level, not on the baseline hazard.
Sample sizes are whole numbers: group 1 is rounded up, and group 2 is
`ratio` times group 1, rounded up.

Results match
[`power.t.test()`](https://rdrr.io/r/stats/power.t.test.html) and
[`power.prop.test()`](https://rdrr.io/r/stats/power.prop.test.html) for
the sample size. Their power can differ in the sixth decimal because
those functions leave out the opposite tail of a two-sided test, which
is kept here.

## Value

An object with a one-row `table` data frame holding the inputs, the
power, and the sample sizes (or events).

## Examples

``` r
power_twomeans(0, 10, sd = 15, power = 0.8)
#> Estimated sample sizes and power for a two-sample means test
#> t test assuming sd1 = sd2 = sd
#> Ho: m2 = m1  versus  Ha: m2 != m1
#> 
#> alpha = 0.0500
#> power = 0.8076
#>     N = 74
#>    N1 = 37
#>    N2 = 37
#> N2/N1 = 1.0000
#> delta = 10.0000
#>    m1 = 0.0000
#>    m2 = 10.0000
#>    sd = 15.0000
power_twomeans(0, 10, sd = 15, n = 60)
#> Estimated sample sizes and power for a two-sample means test
#> t test assuming sd1 = sd2 = sd
#> Ho: m2 = m1  versus  Ha: m2 != m1
#> 
#> alpha = 0.0500
#> power = 0.7187
#>     N = 60
#>    N1 = 30
#>    N2 = 30
#> N2/N1 = 1.0000
#> delta = 10.0000
#>    m1 = 0.0000
#>    m2 = 10.0000
#>    sd = 15.0000
power_twoproportions(0.25, 0.15, power = 0.8)
#> Estimated sample sizes and power for a two-sample proportions test
#> Pearson's chi-squared test
#> Ho: p2 = p1  versus  Ha: p2 != p1
#> 
#> alpha = 0.0500
#> power = 0.8000
#>     N = 500
#>    N1 = 250
#>    N2 = 250
#> N2/N1 = 1.0000
#> delta = 0.1000
#>    p1 = 0.2500
#>    p2 = 0.1500
power_cox(0.5, power = 0.8, prob_event = 0.4)
#> Estimated power and events for a Cox proportional hazards model
#> Schoenfeld's log-rank approximation
#> Ho: HR = 1  versus  Ha: HR != 1
#> 
#>         alpha = 0.0500
#>         power = 0.8039
#>        Events = 66
#>             N = 165
#>  Hazard ratio = 0.5000
#> Share exposed = 0.5000
```

# Learn mStats

Every lesson in one place. New to mStats? Start with the first lesson
under **Start here**, then follow the “Next” link at the bottom of each
page. Each lesson uses a small public epidemiology dataset, so you can
run it as it is.

## Start here

| Lesson | What you learn |
|----|----|
| [Describing data with mStats](https://myominnoo.github.io/mStats/articles/descriptive-statistics.md) | [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md), [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md), [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) and how the output reads. **Begin here.** |
| [Getting help](https://myominnoo.github.io/mStats/articles/getting-help.md) | Help pages, examples and finding the R twin of a Stata command. |
| [How mStats commands are written](https://myominnoo.github.io/mStats/articles/syntax.md) | Pipes, grouped data in place of `by:`, and tidyselect arguments. |

## Data management

| Lesson | What you learn |
|----|----|
| [Working with subsets of data](https://myominnoo.github.io/mStats/articles/subsetting.md) | Stata’s `if` as [`filter()`](https://dplyr.tidyverse.org/reference/filter.html), and how `NA` differs from Stata’s missing. |
| [Missing values](https://myominnoo.github.io/mStats/articles/missing-values.md) | Counting, recoding and excluding missing values. |
| [Reading and saving data files](https://myominnoo.github.io/mStats/articles/reading-and-saving.md) | Stata, CSV and R data files. |
| [Reading text data files](https://myominnoo.github.io/mStats/articles/importing-text-data.md) | Delimited and fixed-width text. |
| [Working with dates](https://myominnoo.github.io/mStats/articles/dates.md) | Parsing, formatting and date arithmetic. |
| [Labelling data, variables and values](https://myominnoo.github.io/mStats/articles/labelling.md) | Labels, factors and value labels. |
| [Creating and recoding variables](https://myominnoo.github.io/mStats/articles/creating-variables.md) | [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html), [`case_when()`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html) and [`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md). |
| [Keeping and dropping variables and observations](https://myominnoo.github.io/mStats/articles/keeping-and-dropping.md) | [`select()`](https://dplyr.tidyverse.org/reference/select.html) and [`filter()`](https://dplyr.tidyverse.org/reference/filter.html). |
| [Working across many variables](https://myominnoo.github.io/mStats/articles/across-variables.md) | One step for many columns. |
| [Summarising groups into one row each](https://myominnoo.github.io/mStats/articles/collapsing.md) | [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md) and [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html). |
| [Combining data: appending and merging](https://myominnoo.github.io/mStats/articles/combining-data.md) | Stacking and joining datasets. |
| [Reshaping data from wide to long](https://myominnoo.github.io/mStats/articles/reshaping-wide-to-long.md) | [`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md). |
| [Reshaping data from long to wide](https://myominnoo.github.io/mStats/articles/reshaping-long-to-wide.md) | [`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md). |

## Statistics and tests

| Lesson | What you learn |
|----|----|
| [An overview of statistical tests](https://myominnoo.github.io/mStats/articles/statistical-tests.md) | Choosing between t, rank-sum, ANOVA and proportion tests. |
| [Paired and repeated measurements](https://myominnoo.github.io/mStats/articles/paired-and-repeated-measurements.md) | Paired tests and what mStats leaves out. |
| [Tables for categorical outcomes](https://myominnoo.github.io/mStats/articles/categorical-outcome-tables.md) | Cross-tabulations, risk and odds ratios. |
| [Comparing groups, with and without adjustment](https://myominnoo.github.io/mStats/articles/adjusted-group-comparisons.md) | One-way ANOVA, ANCOVA and adjusted means. |

## Graphics

| Lesson | What you learn |
|----|----|
| [Graphics: an introduction](https://myominnoo.github.io/mStats/articles/graphics-introduction.md) | Histograms, box plots, bars and scatter plots with ggplot2. |
| [Graphics: kinds of two-way plots](https://myominnoo.github.io/mStats/articles/graphics-twoway.md) | One layer for each Stata `twoway` plot. |
| [Graphics: scatter plots](https://myominnoo.github.io/mStats/articles/graphics-scatter.md) | Markers, labels, jitter and connecting lines. |
| [Graphics: combining plots](https://myominnoo.github.io/mStats/articles/graphics-combining.md) | Facets, layers and several plots on a page. |
| [Graphics: titles, labels and appearance](https://myominnoo.github.io/mStats/articles/graphics-options.md) | Text, size and colours. |

## Modelling and epidemiology

| Lesson | What you learn |
|----|----|
| [Regression diagnostics, interactions and curves](https://myominnoo.github.io/mStats/articles/regression-diagnostics-and-interactions.md) | Checking a linear model, then relaxing it. |
| [Introductory logistic regression](https://myominnoo.github.io/mStats/articles/introductory-logistic-regression.md) | Odds ratios, predicted probabilities and margins. |
| [Checking a logistic model](https://myominnoo.github.io/mStats/articles/checking-a-logistic-model.md) | Goodness of fit, classification, ROC and influence. |
| [Agreement and diagnostic accuracy](https://myominnoo.github.io/mStats/articles/agreement-and-roc.md) | Kappa, ROC curves and comparing them. |
| [Competing risks](https://myominnoo.github.io/mStats/articles/competing-risks.md) | Cumulative incidence and Fine–Gray regression. |

## Research workflows

| Lesson | What you learn |
|----|----|
| [From questionnaire to analysis-ready data](https://myominnoo.github.io/mStats/articles/questionnaire-to-analysis-ready-data.md) | Coding, reverse scoring and scale reliability. |

[All articles, in one
list](https://myominnoo.github.io/mStats/articles/index.md)

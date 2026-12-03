# Vignettes from the Epicalc book: a plan

Source: Virasakdi Chongsuvivatwong, *Analysis of Epidemiological Data Using R
and Epicalc* (TDR/WHO, 2008; 328 pages), downloaded on 3 December 2026 from a
CRAN mirror (`doc/contrib/Epicalc_Book.pdf`). Status: **proposal, nothing
written**. Treat the book as a source of lesson topics and an epidemiology
teaching order. Write original text and code; do not copy its prose, output or
exercises. Link to it from each vignette.

## What the book offers

It teaches epidemiological analysis in R in 27 chapters: R basics (1 to 4),
exploration, dates and data management (5, 6, 10), one outbreak followed
through time, risk and odds (7 to 9), linear and generalized linear models
(11 to 14), binary, matched, polytomous and ordinal outcomes (15 to 18), counts
(19), multilevel models (20), survival (21, 22), attitudes and scales (23),
sample size (24), documentation and large data (25, 26) and manuscript tables
(27). Its strength is an epidemiologist's order: describe, compare risks,
handle confounding, then model.

## Datasets

The Epicalc package is no longer on CRAN, but its author's successor package
**epiDisplay** (3.7.0.0, GPL >= 2, installed here) ships the book's datasets:
`Oswego`, `Outbreak`, `VC1to1`, `VC1to6`, `Ectopic`, `Montana`, `Compaq`,
`Attitudes`, `VCT`, `Xerop`, `Planning`, `Sleep3`, `BP`, `Bang`, `SO2`,
`Suwit`, `HW93`, `DHF99`, `Decay`, `Timing`, `Marryage`, `ANCdata`, `Hakimi`,
and the IUD trial data. Add epiDisplay to `Suggests` and guard each chunk with
`requireNamespace()`, as the other vignettes do. Check each dataset's help page
for its source before using it.

## What mStats already covers

Skip chapters 1 to 4 (R basics; not mStats's job), 25 and 26. These topics are
already lessons: descriptive statistics (ch. 5), dates (ch. 6), data
management (ch. 10), introductory and checked logistic regression (ch. 15),
Cronbach's alpha (the Acock questionnaire lesson, ch. 23) and competing risks.
Do not repeat them.

## Proposed new vignettes

A new series, **"Epidemiology, the R way"**, shown as its own section on the
Learn page. Each lesson is an investigation or study design, not a command
tour, and ends with the standard data box, annotated output, interpretation
and caveats block.

| # | Lesson | Epicalc chapters | Dataset | mStats commands |
|---|---|---|---|---|
| 1 | Outbreak investigation: describing time and person | 7 | `Outbreak` (sports-day food poisoning, Thailand 1990) | `tab`, `summ`, date handling, epidemic curve with ggplot2 |
| 2 | Outbreak: risk ratios, attributable risk and dose-response | 8 | `Outbreak` | `cs`, `tabodds`, `nptrend` |
| 3 | Odds ratios, confounding and effect modification | 9 | `Oswego` | `cc`, `mhodds`, `tabodds`, stratified Mantel-Haenszel |
| 4 | Matched case-control studies: 1:1 and 1:n | 16 | `VC1to1`, `VC1to6` (oesophageal cancer) | `mcc`, `clogit_reg` |
| 5 | Case-control study with a risk factor and bias | 15 | `Ectopic` | `cc`, `logistic`, `lincom` |
| 6 | Counts and rates: Poisson and negative binomial | 19 | `Montana` (arsenic and respiratory deaths) | `poisson_reg`, `nbreg`, `estat_gof`, `ir`, `dstdize` |
| 7 | Multi-category and ordinal outcomes | 17, 18 | `Bang` (living children by age, urban, contraceptive use) | `mlogit`, `ologit` |
| 8 | Survival: Kaplan-Meier to Cox | 21, 22 | `Compaq` (cancer survival) | `stset`, `sts_list`, `sts_test`, `stcox`, `estat_phtest` |
| 9 | Stratified and curvilinear linear regression | 11 to 13 | `BP`, `SO2` | `regress`, `predict`, `margins`, `linktest` |
| 10 | Generalized linear models: choosing the family and link | 14 | `Decay` or `Suwit` | `glm_reg`, `binreg` |
| 11 | Attitudes and scales for surveys | 23 | `Attitudes`, `VCT` | `alpha`, `dtable`, `tab` |
| 12 | Tables for a manuscript | 27 | `Oswego` or `Compaq` | `dtable`, `table_stat` |

Lesson 12 overlaps the Acock categorical-tables vignette, so keep it short
and focused on `dtable()` and export.

## Gaps and decisions

1. **Sample size and power (ch. 24)**: mStats has no `power` commands. Either
   add `power_twomeans()`, `power_twoproportions()` and `sampsi`-style helpers
   (a command project of its own, following the cycle in STATUS.md), or write
   the vignette around base R's `power.t.test()` and `power.prop.test()` and say
   so. Recommend the second now, the first later.
2. **Multilevel models (ch. 20)**: mStats has none. Do not write a lesson. Add
   the topic to the command inventory as a gap, and point to lme4 or nlme in
   the paired and repeated-measurements vignette.
3. **Dataset origin and licence**: the datasets are teaching data from a book.
   Check epiDisplay's help pages and the GPL terms before shipping any text
   that describes the studies. Describe them in our own words.
4. **Overlap with the planned holistic articles**: the Oswego outbreak, wcgs
   cohort and matched case-control examples already on the later list become
   lessons 3, 4 and 8 here, so merge the two lists rather than keep both.

## Order of work

1. Lessons 1 to 3 (outbreak and confounding), the core of the book's teaching
   order.
2. Lessons 4 and 5 (case-control).
3. Lessons 6 to 8 (counts, categorical outcomes, survival).
4. Lessons 9 to 12.
5. Per lesson: write, render, check each interpretation against the printed
   numbers, then `verify.R full` and `check_pkgdown()`. Commit and push after
   each group, per AGENTS.md. Update STATUS.md, NEWS.md and the Learn page.

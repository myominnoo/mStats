# Datasets for vignettes

A plan for replacing the Stata Press and UCLA data files in the vignettes with
small, public epidemiology datasets that ship in R packages. Status: **implemented
on 3 December 2026** (every Stata-tutorial and Acock vignette now uses the
datasets below; the mapping section is the plan, and the vignettes are the final
record). Every dataset below was installed and loaded on
3 December 2026, and the intended mStats command was run on most. The main datasets used are `Epi::births`,
`MASS::birthwt`, `outbreaks::fluH7N9_china_2013` and the others in the mapping.

## Why change

- Most Stata-tutorial vignettes download `auto.dta`, `lbw.dta`, `hsb2.dta` or
  `sp500.dta` from stata-press.com or stats.oarc.ucla.edu. That needs the
  network, breaks if the sites move, and ties the examples to files we do not
  own (see the originality rule in [PLAN.md](../PLAN.md)).
- Package datasets load offline, are versioned with the package, and let
  vignettes build on CRAN and in CI without downloads.
- An epidemiology package should teach with epidemiology data.

Benchmarks are unaffected: they compare against values printed in Stata's
manuals and keep using the hashed downloads in `benchmarks/sources.csv`.

## Selection rules

1. Small enough to print and read (up to a few thousand rows).
2. Public and installable from CRAN; no registration.
3. Real study data or a well-known teaching set, with a help page that names
   the source.
4. Variables that suit the lesson: dates, missing values, labels, a binary
   outcome, person-time, repeated measures.
5. Prefer packages already installed with R (`datasets`, `MASS`, `survival`).
   Everything else goes in `Suggests`, and each vignette guards its use with
   `requireNamespace()` so it still renders when a package is missing.

## Core set

All installed and loaded on 3 December 2026. **`epitools` was removed from CRAN
on 30 November 2026**, so `Oswego` and `wcgs` now come from `epiDisplay::Oswego`
(75 rows, 20 columns) and `faraway::wcgs` (3154 rows, 13 columns).

| Dataset | Package | Study and use |
|---|---|---|
| `birthwt` | MASS | 189 births, low birth weight (binary) with age, mother's weight, smoking, race. Logistic regression, tables, tests. Replaces `lbw.dta`. |
| `births` | Epi | 500 singleton births in a London hospital: weight, gestation, maternal age, hypertension. Continuous outcomes, scatter plots, regression. Replaces `auto.dta` in the regression and graphics lessons. |
| `infert` | datasets | 248 women, case-control study of infertility with matched sets. `cc`, `mcc`, conditional logistic regression. |
| `bdendo`, `bdendo11` | Epi | Case-control study of endometrial cancer, 1:4 matched (315 rows) and 1:1 subset (126 rows). Matched analysis. |
| `Oswego` | epiDisplay | Gastrointestinal illness at a 1940 church supper in Oswego County. Attack rates, `cs`, two-way tables, chi-squared. |
| `wcgs` | faraway | Western Collaborative Group Study: behaviour type and coronary heart disease in men. Cohort risk ratios, logistic regression, Table 1. |
| `trial` | gtsummary | 200 patients with tumour response, death, age, grade, stage, treatment. Table 1 with `dtable()`. |
| `veteran`, `lung`, `mgus2` | survival | Lung cancer trials and a monoclonal gammopathy cohort. `stset`, Kaplan-Meier, Cox, competing risks (`mgus2`). |
| `nickel` | Epi | Cohort of nickel smelters in South Wales (679 rows): person-time, rates, Poisson models. |
| `lungDK` | Epi | Male lung cancer incidence in Denmark by age and period (columns `Ax`, `Px`, `D`, `Y`). Rates, standardisation, Poisson. |
| `aSAH` | pROC | 113 patients with subarachnoid haemorrhage: a biomarker and outcome. `roctab`, `roccomp`, `lroc`. |
| `diagnoses` | irr | 30 patients rated by 6 raters. `kap`. |
| `nhanes` | mice | 25 rows with gaps in age, BMI, hypertension, cholesterol. Missing values. |
| `fluH7N9_china_2013` | outbreaks | Line list of H7N9 cases with onset and report dates. Dates, epidemic curves. |
| `Theoph`, `Indometh` | datasets | Repeated drug concentrations over time, already long. Reshaping wide and long. |
| `sleep` | datasets | Ten patients, two drugs. Paired tests. Already used. |

### Check results

Row counts and columns are as loaded. "Run" is the mStats command tried on it.

| Dataset | Rows x cols | Run | Notes |
|---|---|---|---|
| `MASS::birthwt` | 189 x 10 | `logistic`, `tab` | No missing values. |
| `Epi::births` | 500 x 8 | `regress`, `tab` | 20 missing values. Load with `data(births, package = "Epi")`. |
| `datasets::infert` | 248 x 8 | `cc`, `clogit_reg` | Matched by `stratum`. |
| `Epi::bdendo11` | 126 x 13 | `clogit_reg` | 37 missing values; drop them first. |
| `epiDisplay::Oswego` | 75 x 20 | `cs`, `tab` | Illness and foods are already logical. Vanilla ice cream gives the famous risk ratio, 5.57. |
| `faraway::wcgs` | 3154 x 13 | `cs`, `logistic` | `chd` is a yes/no factor: convert to 0/1 before `logistic()`. |
| `gtsummary::trial` | 200 x 8 | `dtable` | 28 missing values. |
| `survival::veteran`, `lung`, `mgus2` | 137, 228, 1384 | `stset`, `stcox`, `sts_list` | Use `survival::lung`; `data()` does not find them. |
| `Epi::nickel` | 679 x 7 | loads only | Dates of birth and follow-up; needs person-time work. |
| `Epi::lungDK` | 220 x 9 | `poisson_reg` | Rates with `exposure = Y`. |
| `pROC::aSAH` | 113 x 7 | `roctab` | Make the outcome 0/1 first. |
| `irr::diagnoses` | 30 x 6 | `kap` | Raters are text labels; `kap()` needs numeric codes. |
| `mice::nhanes` | 25 x 4 | `summ`, `codebook` | 27 missing values. |
| `outbreaks::fluH7N9_china_2013` | 136 x 8 | `describe` | 208 missing values; real dates. |
| `datasets::Indometh` | 66 x 3 | `reshape_wide` | Shared time grid: wide form is 6 x 12. |
| `datasets::Theoph` | 132 x 5 | loads only | Times differ by subject, so a poor fit for wide reshaping; use `Indometh`. |
| `datasets::sleep` | 20 x 3 | paired tests | Already used. |
| `ISwR::juul` | 1339 x 6 | `summ` | 2065 missing values. |
| `medicaldata::strep_tb` | 107 x 13 | `tab` | One missing value. |
| `MASS::Pima.tr` | 200 x 8 | `logistic` | `type` is a Yes/No factor; convert first. |
| `MASS::Melanoma` | 205 x 7 | `stset`, `stcox` | Status 1 is death from melanoma. |
| `MASS::Aids2` | 2843 x 7 | `describe` | Diagnosis and death dates. |

Other datasets loaded without error but were not run through mStats:
`bdendo`, `Outbreak`, `stroke`, `malaria`, `scurvy`, `esoph_ca`, `covid_testing`
(15,524 rows, mostly missing values, so large for a lesson), `Ectopic`, `VC1to6`,
`esoph`, `UCBAdmissions`.

## More candidates found

Worth considering as alternatives or extras. Row counts and variables should be
checked after install; the descriptions come from package documentation.

**Case-control, cohort and trial teaching data**

| Dataset | Package | Notes |
|---|---|---|
| `esoph` | datasets | Case-control study of oesophageal cancer (age, alcohol, tobacco) in grouped counts. Weighted tables and trend tests (`nptrend`). |
| `esoph_ca` | medicaldata | Case-control study of oesophageal cancer, individual records. |
| `strep_tb` | medicaldata | Reconstructed 1948 streptomycin trial for tuberculosis. A landmark randomised trial for `cs`, `tab`. |
| `scurvy` | medicaldata | Reconstructed James Lind scurvy trial of 1757. A short, memorable randomised example. |
| `indo_rct`, `licorice_gargle`, `polyps`, `opt` | medicaldata | Randomised trials with binary and continuous outcomes. |
| `cytomegalovirus`, `blood_storage` | medicaldata | Retrospective cohorts for Cox models and logistic regression. |
| `covid_testing` | medicaldata | 2020 SARS-CoV-2 testing results. Cross-sectional tables, test performance. |
| `Ectopic` | epiDisplay | Case-control: abortion history and ectopic pregnancy. |
| `VC1to1`, `VC1to6` | epiDisplay | Matched case-control oesophageal cancer with one and with up to six controls per case. |
| `Outbreak` | epiDisplay | A food poisoning outbreak at a sports day in Thailand (1094 rows, 13 columns, many missing values). |
| `Montana`, `HW93` | epiDisplay | Arsenic exposure and respiratory deaths; hookworm prevalence and intensity. |
| `thoro` | Epi | Thorotrast study cohort (2470 rows) for survival and rates. |
| `diet` | Epi | Diet and heart disease cohort (337 rows), used for nested case-control sampling. |
| `Pima.tr`, `Pima.te` | MASS | Diabetes in Pima Indian women; binary outcome for logistic and ROC lessons. |
| `Melanoma` | MASS | Survival after surgery for melanoma, with time, status and ulceration. |
| `Aids2` | MASS | Australian AIDS cases with diagnosis and death dates. Dates and survival. |
| `pbc`, `colon`, `flchain` | survival | Primary biliary cirrhosis, a colon cancer trial, free light chains. Larger survival examples. |
| `UCBAdmissions` | datasets | Berkeley admissions, the standard example of confounding and Simpson's paradox. |

**From Dalgaard's *Introductory Statistics with R* (package ISwR)**

| Dataset | Notes |
|---|---|
| `juul`, `juul2` | IGF-I in 1339 people by age and sex, with Tanner stage. Missing values, group comparisons. |
| `thuesen` | Ventricular shortening velocity and blood glucose in 24 type 1 diabetics. Small regression example. |
| `malaria` | Antibody levels in 100 children by malaria exposure. |
| `stroke` | Estonian stroke cases with dates. Dates and survival. |
| `bcmort` | Breast cancer mortality and screening. Rates. |
| `melanom`, `nickel`, `eba1977` | Melanoma survival, nickel smelters, lung cancer rates by age and city. |

## Proposed mapping

One dataset per vignette keeps each lesson self-contained.

| Vignette | Now | Proposed |
|---|---|---|
| `getting-help`, `syntax` | `auto`, `mtcars` | `births` (Epi) or `birthwt` |
| `descriptive-statistics` | `auto` | `births` |
| `statistical-tests` | `auto` | `birthwt` for t tests; `Oswego` for chi-squared |
| `reading-and-saving` | `auto` | `births`, saved and reloaded |
| `importing-text-data` | small inline files | keep, or a CSV written from `births` |
| `labelling` | `auto` | `birthwt` (recode 0/1 variables, add labels) |
| `subsetting`, `keeping-and-dropping` | `auto` | `births` or `wcgs` |
| `creating-variables` | `auto` | `birthwt`, `wcgs` |
| `across-variables`, `collapsing`, `combining-data` | small inline tables | `wcgs` or `lungDK` for collapsing; split `births` into mother and baby tables for combining |
| `missing-values` | inline table | `nhanes` (mice) or `juul` |
| `dates` | inline table | `fluH7N9_china_2013` or `stroke` |
| `reshaping-wide-to-long`, `reshaping-long-to-wide` | inline tables | `Theoph` or `Indometh` |
| `graphics-introduction` | `auto` | `births` |
| `graphics-scatter`, `-combining`, `-options` | `hsb2` (education scores) | `births`, `birthwt` |
| `graphics-twoway` | `hsb2`, `sp500` | `births` for scatter; an epidemic curve from `fluH7N9_china_2013` for time plots |
| `checking-a-logistic-model` | `lbw` | `birthwt` or `wcgs` |
| `agreement-and-roc` | `mtcars` | `aSAH` and `diagnoses` |
| `competing-risks` | `mgus2` | `mgus2` (keep) |
| Acock: adjusted comparisons, diagnostics | `mtcars` | `births` and `birthwt` |
| Acock: logistic, categorical tables | `birthwt` | `wcgs`, `Oswego` |
| Acock: paired measurements | `sleep` | `sleep` (keep) |
| Acock: questionnaire | simulated | simulated (keep) |

## Revision plan

Work in five batches, one commit each, so every step can be rendered, checked
and reverted on its own.

**Batch 0: setup**
- Add the new packages to `Suggests`. Pick packages with stable maintainers
  first; `epitools` leaving CRAN shows the risk.
- Give each vignette a setup chunk that tests `requireNamespace()` for its
  data package and sets `eval` accordingly. Without the package the vignette
  still builds and says what is missing.
- Settle one loading pattern: `data(births, package = "Epi")` for datasets that
  `data()` can find, `survival::lung` for the rest.

**Batch 1: managing data** (`getting-help`, `syntax`, `descriptive-statistics`,
`reading-and-saving`, `importing-text-data`, `labelling`, `creating-variables`,
`keeping-and-dropping`, `subsetting`). These carry the most `auto.dta`. Use
`births` and `birthwt`. `reading-and-saving` writes a dataset to a temporary
`.dta` and reads it back, so it still teaches reading Stata files without a
download.

**Batch 2: transforming data** (`across-variables`, `collapsing`,
`combining-data`, `missing-values`, `dates`, `reshaping-wide-to-long`,
`reshaping-long-to-wide`). Replace inline toy tables with `wcgs`, `lungDK`,
split `births`, `nhanes`, `fluH7N9_china_2013` and `Indometh`.

**Batch 3: tests and models** (`statistical-tests`, `checking-a-logistic-model`,
`agreement-and-roc`). Use `birthwt`, `Oswego`, `wcgs`, `aSAH` and `diagnoses`.

**Batch 4: graphics** (`graphics-introduction`, `-twoway`, `-scatter`,
`-combining`, `-options`). They use `hsb2` and `sp500` today. Use `births` for
scatter, box and bar plots, and an epidemic curve from `fluH7N9_china_2013`
for time plots.

**Batch 5: Acock series and survival.** Move the Acock lessons to `births`,
`birthwt` and `wcgs`. Keep `competing-risks` on `mgus2`, and keep the paired
and questionnaire lessons as they are.

**For every vignette**
1. Rewrite the prose around the new data. Keep the link to the source
   tutorial for structure, but remove any claim that numbers match its output.
2. Re-run each chunk and read the output: statements such as "smokers have
   about twice the odds" must match what the code prints.
3. Render it, then run `verify.R full` and `pkgdown::check_pkgdown()` after
   each batch.
4. Search for leftovers: `stata-press`, `oarc`, `auto.dta`, `hsb2`, `sp500`.
5. Update `STATUS.md` and `NEWS.md` in the batch commit.

**Pitfalls found during checking**
- Factor outcomes (`wcgs$chd`, `Pima.tr$type`) must become 0/1 before
  `logistic()`. Show that conversion as a teaching point.
- `kap()` needs numeric codes, not text labels.
- Several datasets have many missing values (`juul`, `Outbreak`, `covid_testing`).
  That helps `missing-values` but would clutter other lessons: filter or choose
  variables deliberately.

**Decisions (owner, 3 December 2026)**
- **One main dataset per vignette.** Add a second dataset only when it makes the
  lesson clearer or shorter, for example a second table to merge or a long
  table to reshape. Use `births` for continuous-outcome lessons and `birthwt`
  for binary-outcome lessons.
- **Keep the Stata-tutorial structure** of the UCLA-following vignettes. Only
  the data change.
- **Holistic epidemiology examples come later**, as a separate set of
  articles built around epidemiology questions (for example an outbreak
  investigation on `Oswego`, a cohort analysis on `wcgs`, a matched
  case-control study on `bdendo11`). They are not part of this revision.

## Before implementing

1. Install the missing packages and check that each dataset loads with the
   variables the lesson needs.
2. Add the packages to `Suggests` and guard each vignette chunk with
   `requireNamespace()`, so a missing package does not break the build.
3. Write original prose; cite each dataset's source and licence from its help
   page. Do not copy help-page text.
4. Rewrite one vignette at a time, then run `verify.R full` and
   `pkgdown::check_pkgdown()`.
5. Update `STATUS.md` and `NEWS.md` in the same commit, as `AGENTS.md` requires.

## Sources

- [epitools datasets](https://cran.r-universe.dev/epitools) (`Oswego`, `wcgs`, `wnv`)
- [Epi manual](https://cran.r-project.org/web/packages/Epi/Epi.pdf) (`bdendo`, `births`, `diet`, `lungDK`, `nickel`, `thoro`)
- [epiDisplay manual](https://cran.r-project.org/web/packages/epiDisplay/epiDisplay.pdf) (`Ectopic`, `VC1to1`, `VC1to6`, `Outbreak`, `Oswego`, `Montana`, `HW93`)
- [medicaldata](https://higgi13425.github.io/medicaldata/) (19 teaching datasets)
- [ISwR manual](https://cran.r-project.org/web/packages/ISwR/ISwR.pdf) (Dalgaard's data)
- [CRAN Task View: Epidemiology](https://cran.r-project.org/web/views/Epidemiology.html)

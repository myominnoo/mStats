# Stata command inventory

Every entry in Stata 19's [D], [R], [ST] and [META] reference manuals, and where
mStats stands on it. Entry names come from the manuals' headings;
the statuses are ours. The [META] inventory was added 3 December 2026 to scope
the meta-analysis command family.

- **mStats**: an mStats command covers it.
- **partial**: an mStats command covers a documented subset; open parts remain.
- **R**: base R or a widely used package already does it; *In R* names it.
- **next** / **later**: not covered. *next* marks commands common in
  applied epidemiology and biostatistics.
- **out of scope**: Stata housekeeping, programming or file system tools with
  no place in an R package.

## Summary

| Manual | mStats | partial | R | next | later | out of scope |
|---|---|---|---|---|---|
| [D] Data management | 15 | 0 | 46 | 0 | 2 | 77 |
| [R] Base reference | 69 | 3 | 32 | 6 | 144 | 46 |
| [ST] Survival analysis | 19 | 0 | 0 | 6 | 13 | 0 |
| [META] Meta-analysis | 11 | 0 | 0 | 0 | 15 | 0 |

## [D] Data management

| Stata | Status | In R |
|---|---|---|
| `append` | mStats | `append_data` |
| `assert` | R | `stopifnot()` |
| `assertnested` | later |  |
| `bcal` | out of scope |  |
| `by` | R | `dplyr::group_by()` |
| `cd` | out of scope |  |
| `cf` | out of scope |  |
| `changeeol` | out of scope |  |
| `checksum` | out of scope |  |
| `clear` | out of scope |  |
| `clonevar` | R | `dplyr::mutate()` |
| `codebook` | mStats | `codebook` |
| `collapse` | mStats | `collapse_data` |
| `compare` | R | `dplyr::count()` |
| `compress` | out of scope |  |
| `contract` | R | `dplyr::count()` |
| `copy` | out of scope |  |
| `corr2data` | out of scope |  |
| `count` | mStats | `count_obs` |
| `cross` | R | `tidyr::expand_grid()` |
| `datasignature` | out of scope |  |
| `describe` | mStats | `describe` |
| `destring` | R | `readr::parse_number()` |
| `dir` | out of scope |  |
| `drawnorm` | out of scope |  |
| `drop` | R | `dplyr::select(), filter()` |
| `ds` | R | `tidyselect helpers` |
| `duplicates` | mStats | `duplicates` |
| `dyngen` | out of scope |  |
| `edit` | out of scope |  |
| `egen` | mStats | `egen` |
| `encode` | mStats | `encode, decode` |
| `erase` | out of scope |  |
| `expand` | R | `tidyr::uncount()` |
| `expandcl` | mStats | `expandcl()` (duplicates whole clusters and assigns copy IDs) |
| `export` | R | `readr, haven, writexl` |
| `filefilter` | out of scope |  |
| `fillin` | R | `tidyr::complete()` |
| `format` | R | `base::format()` |
| `fralias` | out of scope |  |
| `frame change` | out of scope |  |
| `frame copy` | out of scope |  |
| `frame create` | out of scope |  |
| `frame drop` | out of scope |  |
| `frame prefix` | out of scope |  |
| `frame put` | out of scope |  |
| `frame putlabel` | out of scope |  |
| `frame pwf` | out of scope |  |
| `frame rename` | out of scope |  |
| `frames` | R | `several data frames` |
| `frames describe` | out of scope |  |
| `frames dir` | out of scope |  |
| `frames intro` | out of scope |  |
| `frames modify` | out of scope |  |
| `frames reset` | out of scope |  |
| `frames save` | out of scope |  |
| `frames use` | out of scope |  |
| `frget` | out of scope |  |
| `frlink` | out of scope |  |
| `frunalias` | out of scope |  |
| `generate` | R | `dplyr::mutate()` |
| `gsort` | R | `dplyr::arrange()` |
| `hexdump` | out of scope |  |
| `icd` | out of scope |  |
| `icd10` | out of scope |  |
| `icd10cm` | out of scope |  |
| `icd10pcs` | out of scope |  |
| `icd9` | out of scope |  |
| `icd9p` | out of scope |  |
| `import` | R | `readr, haven, readxl` |
| `import dbase` | out of scope |  |
| `import delimited` | R | `readr::read_csv()` |
| `import excel` | R | `readxl` |
| `import fred` | out of scope |  |
| `import haver` | out of scope |  |
| `import haverdirect` | out of scope |  |
| `import parquet` | out of scope |  |
| `import sas` | R | `haven::read_sas()` |
| `import sasxport5` | out of scope |  |
| `import sasxport8` | out of scope |  |
| `import spss` | R | `haven::read_sav()` |
| `input` | R | `tibble::tribble()` |
| `insobs` | R | `dplyr::add_row()` |
| `inspect` | mStats | `inspect` |
| `ipolate` | R | `stats::approx()` |
| `isid` | R | `dplyr::count() |> filter(n > 1)` |
| `jdbc` | out of scope |  |
| `joinby` | R | `dplyr::inner_join()` |
| `label` | mStats | `label_*()` |
| `label language` | out of scope |  |
| `labelbook` | out of scope |  |
| `list` | mStats | `list_obs` |
| `lookfor` | R | `base::grep() on names` |
| `memory` | out of scope |  |
| `merge` | mStats | `merge_data` |
| `mkdir` | out of scope |  |
| `mvencode` | R | `tidyr::replace_na()` |
| `notes` | out of scope |  |
| `obs` | out of scope |  |
| `odbc` | out of scope |  |
| `order` | R | `dplyr::relocate()` |
| `outfile` | later |  |
| `pctile` | R | `stats::quantile()` |
| `putmata` | out of scope |  |
| `range` | R | `base::seq()` |
| `recast` | R | `base::as.*()` |
| `recode` | mStats | `recode_vars` |
| `rename` | R | `dplyr::rename()` |
| `rename group` | R | `dplyr::rename_with()` |
| `reshape` | mStats | `reshape_long, reshape_wide` |
| `rmdir` | out of scope |  |
| `sample` | R | `dplyr::slice_sample()` |
| `save` | R | `haven::write_dta()` |
| `separate` | R | `tidyr::pivot_wider()` |
| `shell` | out of scope |  |
| `snapshot` | out of scope |  |
| `sort` | R | `dplyr::arrange()` |
| `split` | R | `tidyr::separate_wider_delim()` |
| `splitsample` | R | `rsample` |
| `stack` | R | `tidyr::pivot_longer()` |
| `statsby` | R | `group_by() |> summarise()` |
| `sysuse` | R | `datasets` |
| `type` | out of scope |  |
| `unicode` | out of scope |  |
| `unicode collator` | out of scope |  |
| `unicode convertfile` | out of scope |  |
| `unicode encoding` | out of scope |  |
| `unicode locale` | out of scope |  |
| `unicode translate` | out of scope |  |
| `use` | R | `haven::read_dta()` |
| `varmanage` | out of scope |  |
| `vl` | out of scope |  |
| `vl create` | out of scope |  |
| `vl drop` | out of scope |  |
| `vl list` | out of scope |  |
| `vl rebuild` | out of scope |  |
| `vl set` | out of scope |  |
| `webuse` | R | `haven::read_dta(url)` |
| `xpose` | R | `base::t()` |
| `zipfile` | out of scope |  |

## [R] Base reference

| Stata | Status | In R |
|---|---|---|
| `about` | out of scope |  |
| `ado update` | out of scope |  |
| `ameans` | later |  |
| `anova` | mStats | `anova_model` |
| `anova postestimation` | mStats | `predict` |
| `areg` | later |  |
| `areg postestimation` | later |  |
| `bayesboot` | later |  |
| `betareg` | later |  |
| `betareg postestimation` | later |  |
| `binreg` | mStats | `binreg` |
| `binreg postestimation` | later |  |
| `biprobit` | later |  |
| `biprobit postestimation` | later |  |
| `bitest` | R | `stats::binom.test()` |
| `bootstrap` | R | `boot, rsample` |
| `bootstrap postestimation` | later |  |
| `boxcox` | later |  |
| `boxcox postestimation` | later |  |
| `brier` | mStats | `brier()` |
| `bsample` | R | `rsample` |
| `bstat` | later |  |
| `centile` | R | `stats::quantile()` |
| `cfprobit` | later |  |
| `cfprobit postestimation` | later |  |
| `cfregress` | later |  |
| `cfregress postestimation` | later |  |
| `churdle` | later |  |
| `churdle postestimation` | later |  |
| `ci` | mStats | `ci_*(), cii_*()` |
| `clogit` | mStats | `clogit_reg` |
| `clogit postestimation` | mStats | `predict` |
| `cloglog` | mStats | `cloglog` |
| `cloglog postestimation` | later |  |
| `cls` | out of scope |  |
| `cnsreg` | later |  |
| `cnsreg postestimation` | later |  |
| `constraint` | out of scope |  |
| `contrast` | mStats | `margins(contrast = TRUE)` |
| `contrast postestimation` | later |  |
| `correlate` | mStats | `correlate, pwcorr` |
| `cpoisson` | later |  |
| `cpoisson postestimation` | later |  |
| `cumul` | R | `stats::ecdf()` |
| `cusum` | later |  |
| `db` | out of scope |  |
| `demandsys` | later |  |
| `demandsys postestimation` | later |  |
| `display` | R | `print()` |
| `do` | out of scope |  |
| `doedit` | out of scope |  |
| `dotplot` | R | `ggplot2` |
| `dstdize` | mStats | `dstdize, istdize` |
| `dtable` | mStats | `dtable` |
| `eivreg` | later |  |
| `eivreg postestimation` | later |  |
| `esize` | mStats | `esize` |
| `estat classification` | mStats | `estat_classification` |
| `estat gof` | mStats | `estat_gof` |
| `estat ic` | mStats | `estat_ic` |
| `estat summarize` | out of scope |  |
| `estat vce` | out of scope |  |
| `estimates` | R | `keep fits in a list` |
| `estimates describe` | out of scope |  |
| `estimates for` | out of scope |  |
| `estimates notes` | out of scope |  |
| `estimates replay` | out of scope |  |
| `estimates save` | out of scope |  |
| `estimates selected` | out of scope |  |
| `estimates stats` | out of scope |  |
| `estimates store` | R | `keep fits in a list` |
| `estimates table` | R | `modelsummary` |
| `estimates title` | out of scope |  |
| `etable` | R | `modelsummary` |
| `exit` | out of scope |  |
| `exlogistic` | next |  |
| `exlogistic postestimation` | later |  |
| `expoisson` | later |  |
| `expoisson postestimation` | later |  |
| `fp` | partial | `fp_generate()` and `fp_search()` (likelihood search, automatic scaling, frequency weights; analytic weights with Gaussian `regress`) |
| `fp postestimation` | later |  |
| `fracreg` | out of scope |  |
| `fracreg postestimation` | later |  |
| `frontier` | out of scope |  |
| `frontier postestimation` | later |  |
| `fvrevar` | out of scope |  |
| `fvset` | out of scope |  |
| `glm` | mStats | `glm_reg` |
| `glm postestimation` | mStats | `predict` |
| `gmm` | out of scope |  |
| `gmm postestimation` | later |  |
| `grmeanby` | later |  |
| `hausman` | R | `plm` |
| `heckman` | later |  |
| `heckman postestimation` | later |  |
| `heckoprobit` | later |  |
| `heckoprobit postestimation` | later |  |
| `heckpoisson` | later |  |
| `heckpoisson postestimation` | later |  |
| `heckprobit` | later |  |
| `heckprobit postestimation` | later |  |
| `help` | R | `?` |
| `hetoprobit` | later |  |
| `hetoprobit postestimation` | later |  |
| `hetprobit` | later |  |
| `hetprobit postestimation` | later |  |
| `hetregress` | later |  |
| `hetregress postestimation` | later |  |
| `histogram` | R | `ggplot2::geom_histogram()` |
| `icc` | mStats | `icc` |
| `intreg` | mStats | `intreg` |
| `intreg postestimation` | later |  |
| `ivfprobit` | later |  |
| `ivfprobit postestimation` | later |  |
| `ivpoisson` | later |  |
| `ivpoisson postestimation` | later |  |
| `ivprobit` | later |  |
| `ivprobit postestimation` | later |  |
| `ivqregress` | later |  |
| `ivqregress postestimation` | later |  |
| `ivregress` | later |  |
| `ivregress postestimation` | later |  |
| `ivtobit` | later |  |
| `ivtobit postestimation` | later |  |
| `jackknife` | R | `boot` |
| `jackknife postestimation` | later |  |
| `kappa` | mStats | `kap` |
| `kdensity` | R | `ggplot2::geom_density()` |
| `ksmirnov` | R | `stats::ks.test()` |
| `kwallis` | R | `stats::kruskal.test()` |
| `ladder` | later |  |
| `level` | out of scope |  |
| `lincom` | mStats | `lincom` |
| `linktest` | mStats | `linktest` |
| `lnskew0` | later |  |
| `log` | R | `sink(), Quarto` |
| `logistic` | mStats | `logistic` |
| `logistic postestimation` | mStats | `predict, estat_*, lroc, lsens` |
| `logit` | mStats | `logit` |
| `logit postestimation` | mStats | `predict, estat_*` |
| `loneway` | later |  |
| `lowess` | R | `ggplot2::geom_smooth()` |
| `lpoly` | later |  |
| `lroc` | mStats | `lroc` |
| `lrtest` | R | `stats::anova()` |
| `lsens` | mStats | `lsens` |
| `lv` | later |  |
| `makespline` | partial | `makespline()` covers spline families, order, local/Harrell placement, shared and per-variable knots, uniform knots, `distinct`, `replace`, basis/rescaled-column names, rescaling, and `bsepsilon`; Stata weights, `knotsmat()` matrix input, and float storage remain unsupported. |
| `margins` | mStats | `margins` |
| `margins postestimation` | later |  |
| `marginsplot` | mStats | `marginsplot` |
| `mean` | R | `summ()` |
| `mean postestimation` | later |  |
| `mfp` | partial | `mfp()` (iterative closed tests, automatic scaling/centering, frequency weights; analytic weights with Gaussian `regress`) |
| `mfp postestimation` | later |  |
| `misstable` | R | `naniar` |
| `ml` | out of scope |  |
| `mlexp` | out of scope |  |
| `mlexp postestimation` | later |  |
| `mlogit` | mStats | `mlogit` |
| `mlogit postestimation` | mStats | `predict` |
| `more` | out of scope |  |
| `mprobit` | later |  |
| `mprobit postestimation` | later |  |
| `nbreg` | mStats | `nbreg` |
| `nbreg postestimation` | mStats | `predict` |
| `nestreg` | later |  |
| `net` | out of scope |  |
| `net search` | out of scope |  |
| `netio` | out of scope |  |
| `nl` | R | `stats::nls()` |
| `nl postestimation` | later |  |
| `nlcom` | R | `marginaleffects` |
| `nlsur` | later |  |
| `nlsur postestimation` | later |  |
| `npregress kernel` | later |  |
| `npregress kernel postestimation` | later |  |
| `npregress series` | later |  |
| `npregress series postestimation` | later |  |
| `nptrend` | mStats | `nptrend` |
| `ologit` | mStats | `ologit` |
| `ologit postestimation` | mStats | `predict` |
| `oneway` | mStats | `oneway` |
| `oprobit` | mStats | `oprobit` |
| `oprobit postestimation` | later |  |
| `orthog` | later |  |
| `pcorr` | R | `ppcor` |
| `permute` | R | `coin` |
| `pk` | later |  |
| `pkcollapse` | later |  |
| `pkcross` | later |  |
| `pkequiv` | later |  |
| `pkexamine` | later |  |
| `pkshape` | later |  |
| `pksumm` | later |  |
| `poisson` | mStats | `poisson_reg` |
| `poisson postestimation` | mStats | `predict, estat_gof` |
| `predict` | mStats | `predict` |
| `predictnl` | later |  |
| `probit` | mStats | `probit` |
| `probit postestimation` | later |  |
| `proportion` | mStats | `proportion()` (category estimates; no survey weights/standardization) |
| `proportion postestimation` | later |  |
| `prtest` | mStats | `prtest, prtesti` |
| `pwcompare` | partial | `pwcompare()` (factor effects, `at`/`over`, `a:b`, balanced grids, `eform`, `adjustall`; multiequation/survey fits and `post` remain open) |
| `pwcompare postestimation` | later |  |
| `pwmean` | partial | `pwmean()` (raw means; adjustments include Tukey, Scheffe, SNK, Duncan, and Dunnett; reporting views remain open) |
| `pwmean postestimation` | later |  |
| `qreg` | R | `quantreg` |
| `qreg postestimation` | later |  |
| `query` | out of scope |  |
| `ranksum` | mStats | `ranksum` |
| `ratio` | mStats | `ratio()` (one unweighted ratio; no survey design/multiple contrasts) |
| `ratio postestimation` | later |  |
| `reg3` | later |  |
| `regress` | mStats | `regress()` (frequency and analytic weights; analytic weights normalized to sample size) |
| `regress postestimation` | mStats | `predict, estat_vif` |
| `reri` | mStats | `reri` |
| `roc` | later |  |
| `roccomp` | mStats | `roccomp` |
| `rocfit` | later |  |
| `rocfit postestimation` | later |  |
| `rocreg` | later |  |
| `rocreg postestimation` | later |  |
| `rocregplot` | later |  |
| `roctab` | mStats | `roctab` |
| `rreg` | later |  |
| `rreg postestimation` | later |  |
| `runtest` | later |  |
| `rwgen` | later |  |
| `scobit` | later |  |
| `scobit postestimation` | later |  |
| `sdtest` | R | `stats::var.test()` |
| `search` | out of scope |  |
| `serrbar` | later |  |
| `set` | out of scope |  |
| `set cformat` | out of scope |  |
| `set defaults` | out of scope |  |
| `set emptycells` | out of scope |  |
| `set iter` | out of scope |  |
| `set rng` | out of scope |  |
| `set rngstream` | out of scope |  |
| `set seed` | out of scope |  |
| `set showbaselevels` | out of scope |  |
| `signrank` | mStats | `signrank` |
| `simulate` | later |  |
| `sktest` | R | `moments` |
| `slogit` | later |  |
| `slogit postestimation` | later |  |
| `smooth` | later |  |
| `spearman` | R | `stats::cor.test()` |
| `spikeplot` | later |  |
| `ssc` | out of scope |  |
| `stem` | later |  |
| `stepwise` | implemented | Forward, backward, and bidirectional term selection for linear and supported likelihood models; specify entry/removal criteria; inspect final fit and selection history. |
| `suest` | later |  |
| `summarize` | mStats | `summ` |
| `sunflower` | later |  |
| `sureg` | later |  |
| `sureg postestimation` | later |  |
| `swilk` | R | `stats::shapiro.test()` |
| `symmetry` | mStats | `symmetry()` (Bowker, Stuart-Maxwell) |
| `table` | mStats | `table_stat` |
| `table hypothesis tests` | later |  |
| `table multiway` | mStats | `table_stat` |
| `table oneway` | mStats | `table_stat` |
| `table regression` | later |  |
| `table summary` | mStats | `table_stat` |
| `table twoway` | mStats | `table_stat` |
| `tabstat` | mStats | `tabstat` |
| `tabulate oneway` | mStats | `tab` |
| `tabulate twoway` | mStats | `tab (grouped)` |
| `test` | mStats | `test_parm` |
| `testnl` | later |  |
| `tetrachoric` | later |  |
| `tnbreg` | implemented | Mean- or constant-dispersion negative-binomial regression with scalar or row-specific lower truncation, offsets/exposure, frequency weights, robust/clustered variance, and basic prediction. Stata does not provide an upper truncation option for `tnbreg`. |
| `tnbreg postestimation` | later |  |
| `tobit` | mStats | `tobit` |
| `tobit postestimation` | later |  |
| `total` | mStats | `total()` (unweighted; no survey weights/design) |
| `total postestimation` | later |  |
| `tpoisson` | implemented | Left, right, or interval truncation at scalar or row-specific limits, offsets/exposure, frequency weights, robust/clustered variance, and basic prediction. |
| `tpoisson postestimation` | later |  |
| `translate` | out of scope |  |
| `truncreg` | later |  |
| `truncreg postestimation` | later |  |
| `update` | out of scope |  |
| `view` | out of scope |  |
| `vwls` | later |  |
| `vwls postestimation` | later |  |
| `which` | out of scope |  |
| `wildbootstrap` | later |  |
| `zinb` | mStats | `zinb` |
| `zinb postestimation` | later |  |
| `ziologit` | later |  |
| `ziologit postestimation` | later |  |
| `zioprobit` | later |  |
| `zioprobit postestimation` | later |  |
| `zip` | mStats | `zip` |
| `zip postestimation` | later |  |

## [ST] Survival analysis

| Stata | Status | In R |
|---|---|---|
| `ctset` | later |  |
| `cttost` | later |  |
| `estat gofplot` | later |  |
| `ltable` | mStats | `ltable` |
| `snapspan` | later |  |
| `stbase` | later |  |
| `stci` | mStats | `stci` |
| `stcox` | mStats | `stcox` |
| `stcox postestimation` | mStats | `predict, estat_phtest` |
| `stcrreg` | mStats | `stcrreg` |
| `stcrreg postestimation` | later |  |
| `stcurve` | partial | `stcurve` after `stcox`/`streg`, including smoothed Cox hazards |
| `stdescribe` | mStats | `stdescribe` |
| `stfill` | later |  |
| `stgen` | later |  |
| `stintcox` | partial | `stintcox()` (single-record; optional `icenReg`; bootstrap covariance) |
| `stintcox postestimation` | partial | `predict.mstats_fit` (`hr`, `xb`) |
| `stintreg` | partial | `stintreg()` (exponential, Weibull, lognormal, loglogistic; no strata/ancillary covariates) |
| `stintreg postestimation` | partial | `predict.mstats_fit` (`time`, `xb`) |
| `stir` | mStats | `stir` |
| `stmc` | partial | `stmc()` (binary rate ratios, numeric trends, controls, `by`; missing categories not yet supported) |
| `stmgintcox` | later |  |
| `stmgintcox postestimation` | later |  |
| `stmh` | mStats | `stmh` |
| `stptime` | mStats | `stptime` |
| `strate` | mStats | `strate` |
| `streg` | mStats | `streg` |
| `streg postestimation` | mStats | `predict` |
| `sts` | mStats | `sts_*()` |
| `sts generate` | partial | `sts_generate` (unadjusted functions, intervals, counts, `by`; Cox-adjusted survival/failure/hazard, including strata) |
| `sts graph` | mStats | `sts_graph` |
| `sts list` | mStats | `sts_list` |
| `sts test` | mStats | `sts_test` |
| `stset` | mStats | `stset` |
| `stsplit` | mStats | `stsplit` |
| `stsum` | mStats | `stsum` |
| `sttocc` | later |  |
| `stvary` | mStats | `stvary` |

## [META] Meta-analysis

The suite starts by declaring study-level effects or computing them from
summary data, then provides pooling, plots, meta-regression and small-study
effect analyses. `meta` and `metafor` are established R alternatives; the
`next` statuses below are candidates for a native mStats interface, as planned
in [PLAN.md](../PLAN.md).

| Stata | Status | In R |
|---|---|---|
| `meta data` | mStats | `meta_set()` |
| `meta esize` | mStats | `meta_esize()` |
| `meta set` | mStats | `meta_set()` |
| `meta psycorr` | later | `metafor` |
| `meta update` | mStats | `meta_update()` |
| `meta query` | mStats | `meta_query()` |
| `meta forestplot` | mStats | `meta_forestplot()` |
| `meta summarize` | mStats | `meta_summarize()`, `meta_subgroup()` |
| `meta galbraithplot` | later |  |
| `meta labbeplot` | later | `meta` |
| `meta regress` | mStats | `meta_regress()` |
| `meta regress postestimation` | later |  |
| `estat bubbleplot` | later |  |
| `meta funnelplot` | mStats | `meta_funnelplot()` |
| `meta bias` | mStats | `meta_bias()` |
| `meta trimfill` | mStats | `meta_trimfill()` |
| `meta meregress` | later | `metafor` |
| `meta multilevel` | later | `metafor` |
| `meta me postestimation` | later | `metafor` |
| `meta mvregress` | later | `metafor` |
| `meta mvregress postestimation` | later | `metafor` |
| `estat group` | later |  |
| `estat heterogeneity (me)` | later |  |
| `estat heterogeneity (mv)` | later |  |
| `estat recovariance` | later |  |
| `estat sd` | later |  |

Source: [Stata 19 Meta-Analysis Reference Manual](https://www.stata.com/bookstore/meta-analysis-reference-manual/).

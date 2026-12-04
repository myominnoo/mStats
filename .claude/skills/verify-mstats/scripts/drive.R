# User journeys against the installed package. Each journey prints the command
# and its output, then checks facts against base R rather than against mStats.
library(mStats)
options(width = 80)

journey <- function(title, expr) {
  cat("\n## ", title, "\n> ", paste(deparse(substitute(expr)), collapse = " "),
      "\n", sep = "")
  result <- expr
  print(result)
  invisible(result)
}

x <- journey("describe-all", describe(airquality))
stopifnot(x$n == nrow(airquality), x$k == ncol(airquality),
          identical(x$variables$name, names(airquality)),
          identical(x$variables$type,
                    ifelse(vapply(airquality, is.integer, TRUE),
                           "int", "double") |> unname()))

x <- journey("describe-varlist", describe(iris, Species, Sepal.Length))
stopifnot(identical(x$variables$name, c("Species", "Sepal.Length")),
          x$variables$value_labels[1] == nlevels(iris$Species))

# whole-cluster expansion ----------------------------------------------------
expand_data <- data.frame(cluster = rep(c(10L, 20L, 30L), each = 2),
                          row = 1:6, copies = rep(c(2, 1, 3), each = 2))
expanded <- journey("expandcl", expandcl(expand_data, copies, cluster,
                                          generate = "copy_id"))
stopifnot(nrow(expanded) == 12L, length(unique(expanded$copy_id)) == 6L,
          all(vapply(split(expanded$row, expanded$copy_id), length, integer(1))
              == 2L))

# unweighted totals ----------------------------------------------------------
total_fit <- journey("total", total(airquality, Ozone))
total_values <- airquality$Ozone[!is.na(airquality$Ozone)]
total_result <- report_table(total_fit)
total_se <- sqrt(length(total_values)) * sd(total_values)
stopifnot(total_result$obs == length(total_values),
          total_result$total == sum(total_values),
          isTRUE(all.equal(total_result$se, total_se)))
total_by_month <- journey("total-by-month", total(airquality, Ozone, by = Month))
stopifnot(sum(total_by_month$table$total) == sum(total_values))

# ratios of sample totals -----------------------------------------------------
ratio_data <- data.frame(events = c(1, 2, 3, 4), population = c(10, 20, 30, 40),
                         group = c("a", "a", "b", "b"))
ratio_fit <- journey("ratio", ratio(ratio_data, events, population))
ratio_table <- report_table(ratio_fit)
ratio_expected <- sum(ratio_data$events) / sum(ratio_data$population)
stopifnot(isTRUE(all.equal(ratio_table$ratio, ratio_expected)))
ratio_by <- journey("ratio-by-group", ratio(ratio_data, events, population,
                                            by = group))
stopifnot(nrow(ratio_by$table) == 2L,
          isTRUE(all.equal(ratio_by$table$ratio, c(3 / 30, 7 / 70))))

journey("describe-short", describe(mtcars, short = TRUE))
journey("describe-simple", describe(mtcars, simple = TRUE))
journey("describe-numbers", describe(CO2, numbers = TRUE))

cohort <- data.frame(patient_identifier_code = c("A01", "B002"),
                     sex = c(1, 2))
attr(cohort, "label") <- "Pilot cohort"
attr(cohort$sex, "label") <- "Sex recorded at enrolment"
attr(cohort$sex, "labels") <- c(male = 1, female = 2)
x <- journey("describe-labels", describe(cohort))
stopifnot(x$variables$type[1] == "str4", x$variables$value_labels[2] == 2)
journey("describe-fullnames", describe(cohort, fullnames = TRUE))

x <- journey("codebook-detail", codebook(airquality, Ozone, Month))
ozone <- airquality$Ozone[!is.na(airquality$Ozone)]
stopifnot(x$variables$obs[1] == length(ozone),
          x$variables$missing[1] == sum(is.na(airquality$Ozone)),
          all.equal(x$variables$mean[1], mean(ozone)),
          all.equal(x$variables$p50[1], median(ozone)),
          identical(x$values$freq, as.vector(table(airquality$Month))))

journey("codebook-labels", codebook(cohort, header = TRUE))
x <- journey("codebook-compact", codebook(iris, compact = TRUE))
stopifnot(identical(x$variables$unique,
                    unname(vapply(iris, function(v) length(unique(v)), 1L))))
journey("codebook-select", codebook(mtcars, starts_with("d"), compact = TRUE))
visits <- data.frame(site = c(" north", "south east", "south east"),
                     day = as.Date("2026-03-01") + 0:2, flag = 1)
journey("codebook-types", codebook(visits))
journey("codebook-problems", codebook(visits, problems = TRUE))

grouped <- dplyr::group_by(mtcars, am)
x <- journey("codebook-groups", codebook(grouped, mpg, compact = TRUE))
stopifnot(all.equal(x$variables$mean,
                    as.vector(tapply(mtcars$mpg, mtcars$am, mean))))

# phase 1 ----------------------------------------------------------------------

x <- journey("summ", summ(airquality, Ozone, Wind))
stopifnot(all.equal(x$table$mean, c(mean(airquality$Ozone, na.rm = TRUE),
                                    mean(airquality$Wind))))
journey("summ-detail", summ(mtcars, mpg, detail = TRUE))
journey("inspect", inspect(airquality, Ozone))
x <- journey("count", count_obs(airquality, Ozone > 50))
stopifnot(x$table$n == sum(airquality$Ozone > 50, na.rm = TRUE))
journey("list", list_obs(mtcars, mpg, cyl, wt, rows = 1:7, mean = TRUE))
x <- journey("tab-oneway", tab(mtcars, cyl))
stopifnot(identical(x$table$freq, as.vector(table(mtcars$cyl))))
x <- journey("tab-twoway", tab(dplyr::group_by(mtcars, gear), am, row = TRUE, chi2 = TRUE,
                               exact = TRUE))
reference <- suppressWarnings(chisq.test(table(mtcars$am, mtcars$gear),
                                         correct = FALSE))
stopifnot(all.equal(x$stats$chi2, unname(reference$statistic)),
          all.equal(x$stats$p, reference$p.value))
journey("tabstat", tabstat(dplyr::group_by(mtcars, am), mpg, wt, hp,
                           statistics = c("n", "mean", "sd", "median")))

journey("table_stat", table_stat(dplyr::group_by(mtcars, am), cyl, var = mpg,
                                 statistic = c("n", "mean")))

journey("lrtest", lrtest(logit(mtcars, am ~ wt), logit(mtcars, am ~ wt + hp)))
journey("epi_curve", epi_curve(data.frame(onset = as.Date("2024-03-01") + c(0, 1, 1, 4)),
                               onset))
journey("estat_brant", estat_brant(ologit(mtcars, gear ~ mpg + wt)))
journey("power_twoproportions", power_twoproportions(0.25, 0.15, power = 0.8))

# phase 2 ----------------------------------------------------------------------

small <- data.frame(id = 1:4, site = c("b", "a", "b", "a"),
                    v1 = c(1, 2, NA, 4), v2 = c(5, NA, 7, 8))
x <- journey("egen", egen(dplyr::group_by(small, site), total = rowtotal(v1, v2),
                          top = max(v2)))
stopifnot(identical(x$total, c(6, 2, 7, 12)), identical(x$top, c(7, 8, 7, 8)))
journey("recode", recode_vars(small, v1, rules = c("1/2 = 0 'low'",
                              "3/max = 1 'high'"), generate = "level"))
yesno <- label_define(no = 0, yes = 1)
journey("label", codebook(label_values(mtcars, am, labels = yesno), am))
x <- journey("encode-decode",
             decode(encode(small, site, generate = "code"), code,
                    generate = "again"))
stopifnot(identical(x$again, small$site))
journey("duplicates", duplicates(mtcars, cyl, gear))
x <- journey("merge", merge_data(small, data.frame(site = c("a", "c"),
             town = c("north", "south")), by = site, type = "m:1"))
stopifnot(nrow(x) == 5)
journey("append", append_data(small[1:2, ], small[3:4, c("id", "v1")],
                              generate = "source"))
x <- journey("collapse", collapse_data(dplyr::group_by(mtcars, cyl), mpg = mean(mpg),
             n = count(mpg), med = median(wt)))
stopifnot(all.equal(x$mpg, as.vector(tapply(mtcars$mpg, mtcars$cyl, mean))),
          all.equal(x$med, as.vector(tapply(mtcars$wt, mtcars$cyl, median))))
long <- journey("reshape-long", reshape_long(small, "v", i = id, j = "wave"))
x <- journey("reshape-wide", reshape_wide(long, "v", i = id, j = wave))
stopifnot(identical(x$v1, small$v1), identical(x$v2, small$v2))

# phase 3 ----------------------------------------------------------------------

x <- journey("cs-immediate", csi(7, 12, 9, 2, or = TRUE, exact = TRUE))
stopifnot(all.equal(x$table$estimate[2], (7 / 16) / (12 / 14)))
births <- MASS::birthwt
x <- journey("cc-stratified", cc(births, low, smoke, by = race))
reference <- mantelhaen.test(table(births$smoke, births$low, births$race),
                             correct = FALSE)
stopifnot(all.equal(x$table$estimate[x$table$measure == "M-H combined"],
                    unname(reference$estimate)))
journey("tabodds", tabodds(births, low, race, or = TRUE))

# phase 4 ----------------------------------------------------------------------

x <- journey("ttest", ttest(mtcars, mpg, by = am))
stopifnot(all.equal(x$stats$p,
                    t.test(mpg ~ am, mtcars, var.equal = TRUE)$p.value))
journey("ranksum", ranksum(mtcars, mpg, by = am))
journey("oneway", oneway(PlantGrowth, weight, group, bonferroni = TRUE,
                         tabulate = TRUE))
journey("anova", anova_model(warpbreaks, breaks ~ wool * tension))
journey("pwcorr", pwcorr(airquality, Ozone, Temp, Wind, sig = TRUE))
journey("ci", cii_proportions(20, 2, wilson = TRUE))

# phase 5 ----------------------------------------------------------------------

fit <- journey("regress", regress(mtcars, mpg, wt, hp))
stopifnot(all.equal(coef(fit), coef(lm(mpg ~ wt + hp, mtcars))))
fit <- journey("logistic", logistic(births, low ~ age + smoke + factor(race)))
reference <- glm(low ~ age + smoke + factor(race), binomial, births,
                 control = glm.control(1e-14, 100))
stopifnot(all.equal(coef(fit), coef(reference)))
journey("test", test_parm(fit, "factor(race)"))
journey("lincom", lincom(fit, 10 * age + smoke, eform = TRUE))
journey("margins", margins(fit, dydx = c("age", "smoke")))
journey("poisson", poisson_reg(MASS::quine, Days, Sex, Age, irr = TRUE))
journey("nbreg", nbreg(MASS::quine, Days, Sex, Age))
journey("ologit", ologit(mtcars, gear, mpg))
journey("mlogit", mlogit(iris, Species, Sepal.Width, rrr = TRUE))
journey("glm", glm_reg(births, low, age, smoke, family = "binomial",
                       eform = TRUE))

# phase 6 ----------------------------------------------------------------------

lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
journey("sts-list", sts_list(s, by = sex, at = c(100, 500)))
x <- journey("sts-test", sts_test(s, sex))
stopifnot(all.equal(x$stats$chi2, survival::survdiff(
  survival::Surv(time, dead) ~ sex, lung)$chisq))
journey("strate", strate(s, sex, per = 1000))
journey("stdescribe", stdescribe(s))
journey("stsum", stsum(s, by = sex))
journey("stir", stir(s, sex))
journey("stptime", stptime(s, at = c(100, 300, 600), per = 1000))
fit <- journey("stcox", stcox(s, age, sex))
stopifnot(all.equal(unname(coef(fit)), unname(coef(survival::coxph(
  survival::Surv(time, dead) ~ age + sex, lung, ties = "breslow")))))
journey("streg", streg(s, age, sex))
png("sts-graph.png")
sts_graph(s, by = sex)
invisible(dev.off())
stopifnot(file.size("sts-graph.png") > 0)

# phase 7: model checking and Table 1 ----------------------------------------

journey("estat-phtest", estat_phtest(fit, detail = TRUE))
journey("predict-schoenfeld", head(predict(fit, type = "schoenfeld")))
lfit <- logistic(mtcars, am ~ wt + hp)
journey("estat-gof", estat_gof(lfit, group = 4, table = TRUE))
journey("estat-classification", estat_classification(lfit))
x <- journey("lroc", lroc(lfit, nograph = TRUE))
stopifnot(x$area > 0.5, x$area <= 1)
journey("lsens", lsens(lfit, nograph = TRUE))
journey("estat-ic", estat_ic(lfit, logistic(mtcars, am ~ wt)))
journey("estat-vif", estat_vif(regress(mtcars, mpg ~ wt + hp + disp)))
journey("predict-dbeta", head(predict(lfit, type = "dbeta")))
journey("dtable", transform(mtcars, cyl = factor(cyl)) |>
          dplyr::group_by(am) |> dtable(mpg, wt, cyl, test = TRUE))
png("lroc.png")
lroc(lfit)
invisible(dev.off())
stopifnot(file.size("lroc.png") > 0)

# phase 8: specification, agreement, ROC, stci, stcrreg, contrasts ------------

rfit <- regress(mtcars, mpg ~ wt + hp)
journey("linktest", linktest(rfit))
journey("estat-ovtest", estat_ovtest(rfit))
journey("estat-hettest", estat_hettest(rfit, rhs = TRUE, mtest = "holm"))
ratings <- data.frame(a = c(1, 2, 2, 3, 3, 3, 1, 2), b = c(1, 2, 3, 3, 2, 3, 1, 1))
journey("kap", kap(ratings, a, b, wgt = "w", tab = TRUE))
scores <- data.frame(y = mtcars$am, s = -mtcars$wt, q = mtcars$qsec)
journey("roctab", roctab(scores, y, s, detail = TRUE))
journey("roccomp", roccomp(scores, y, s, q))
journey("stci", stci(s, by = sex))
journey("stci-rmean", stci(s, rmean = TRUE))
mg <- survival::mgus2
mg$etime <- with(mg, ifelse(pstat == 1, ptime, futime))
mg$event <- with(mg, ifelse(pstat == 1, 1, 2 * death))
journey("stcrreg", stcrreg(stset(mg, etime, failure = event, failure_values = 1),
                           age, sex, compete = event == 2))
cfit <- logit(transform(mtcars, cyl = factor(cyl)), am ~ wt + cyl)
journey("margins-contrast", margins(cfit, cyl, contrast = TRUE))
png("marginsplot.png")
marginsplot(margins(cfit, cyl))
invisible(dev.off())
stopifnot(file.size("marginsplot.png") > 0)

# measurement and effect sizes -------------------------------------------------

items <- data.frame(item1 = c(1, 2, 3, 4, 5), item2 = c(1, 2, 4, 4, 5),
                    item3 = c(2, 2, 3, 4, 5), group = c("a", "a", "b", "b", "b"))
journey("alpha", alpha(items, item1, item2, item3, item = TRUE))
journey("icc", icc(items, item1, item2, item3, model = "twoway"))
journey("esize", esize(items, item1, by = group))

# meta-analysis effect preparation -------------------------------------------

meta_studies <- data.frame(
  study = c("A", "B", "C"),
  event_t = c(12, 8, 15), n_t = c(100, 90, 110),
  event_c = c(20, 14, 18), n_c = c(100, 95, 105)
)
meta_rr <- journey("meta-esize-RR", meta_esize(
  meta_studies, "RR", study, event_t, n_t, event_c, n_c
))
stopifnot(isTRUE(all.equal(report_table(meta_rr)$yi[1],
                            log((12 / 100) / (20 / 100)))),
          report_stats(meta_rr)$studies == 3L)
generic <- data.frame(study = c("A", "B"), effect = c(-0.2, 0.1),
                      standard_error = c(0.08, 0.12))
meta_input <- journey("meta-set", meta_set(
  generic, effect, standard_error, study
))
meta_settings <- meta_update(meta_input, model = "common", level = 90)
journey("meta-query", meta_query(meta_settings))
journey("meta-update-summary", meta_summarize(meta_settings))
subgroup_data <- data.frame(
  study = paste0("S", 1:6), yi = c(.1, .2, .15, .7, .8, .75),
  sei = rep(.1, 6), group = factor(rep(c("A", "B"), each = 3))
)
journey("meta-subgroup", meta_subgroup(
  meta_set(subgroup_data, yi, sei, study), group, model = "common"
))
stopifnot(nrow(report_table(meta_input)) == 2L)
meta_pool <- journey("meta-summarize", meta_summarize(meta_rr, "random", "DL"))
stopifnot(meta_pool$stats$studies == 3L,
          meta_pool$stats$Q >= 0,
          nrow(meta_pool$studies) == 3L)
if (requireNamespace("ggplot2", quietly = TRUE)) {
  forest <- journey("meta-forestplot", meta_forestplot(meta_pool))
  funnel <- journey("meta-funnelplot", meta_funnelplot(meta_pool,
                                                       contours = TRUE))
  png("meta-forestplot.png")
  print(forest)
  invisible(dev.off())
  png("meta-funnelplot.png")
  print(funnel)
  invisible(dev.off())
  stopifnot(file.size("meta-forestplot.png") > 0,
            file.size("meta-funnelplot.png") > 0)
}
meta_moderators <- data.frame(study = paste0("S", 1:6),
  yi = c(.1, .3, .5, .7, .8, 1), sei = c(.1, .2, .15, .18, .12, .2),
  moderator = c(0, 0, 1, 1, 2, 2))
journey("meta-regress", meta_regress(
  meta_set(meta_moderators, yi, sei, study), ~ moderator, model = "common"
))
journey("meta-bias-egger", meta_bias(meta_set(meta_moderators, yi, sei, study),
                                     test = "egger", model = "common"))

# categorical proportions ----------------------------------------------------
proportion_data <- data.frame(
  rating = factor(c("fair", "good", "good", "fair", "excellent", "good"),
                  levels = c("poor", "fair", "good", "excellent")),
  group = c("a", "a", "b", "b", "b", "b")
)
proportion_fit <- journey("proportion", proportion(
  proportion_data, rating, by = group
))
proportion_table <- report_table(proportion_fit)
group_a <- subset(proportion_table, over == "group = a" & category == "good")
stopifnot(group_a$obs == 2L, group_a$proportion == 0.5,
          isTRUE(all.equal(group_a$proportion,
                           mean(proportion_data$rating[1:2] == "good"))))

# paired-category symmetry ---------------------------------------------------
symmetry_pairs <- data.frame(
  before = rep(c("Agree", "Disagree", "Unsure"), each = 3),
  after = rep(c("Agree", "Disagree", "Unsure"), times = 3),
  count = c(47, 56, 38, 28, 61, 31, 26, 47, 10)
)
symmetry_data <- symmetry_pairs[rep(seq_len(nrow(symmetry_pairs)),
                                     symmetry_pairs$count), 1:2]
symmetry_fit <- journey("symmetry", symmetry(symmetry_data, before, after))
symmetry_table <- report_table(symmetry_fit)
bowker_reference <- (56 - 28)^2 / 84 + (38 - 26)^2 / 64 + (31 - 47)^2 / 78
stopifnot(isTRUE(all.equal(symmetry_table$chi2[1], bowker_reference)),
          symmetry_table$df[1] == 3L,
          symmetry_table$df[2] == 2L,
          report_stats(symmetry_fit)$pairs == 344L)

# piecewise-linear predictor basis ------------------------------------------
spline_data <- data.frame(x = c(1, 2, 3, 4, 5), outcome = 5:1)
spline_fit <- journey("makespline", makespline(
  spline_data, x, knots = c(2, 4), distinct = 2))
stopifnot(identical(spline_fit$x_1_1, pmax(spline_data$x - 2, 0)),
          identical(spline_fit$x_1_2, pmax(spline_data$x - 4, 0)))

# fractional-polynomial transformations ------------------------------------
fp_data <- data.frame(x = c(1, 2, 4, 8))
fp_fit <- journey("fp-generate", fp_generate(fp_data, x, powers = c(0, 0)))
stopifnot(isTRUE(all.equal(fp_fit$x_1, log(fp_data$x))),
          isTRUE(all.equal(fp_fit$x_2, log(fp_data$x)^2)))
fp_search_data <- data.frame(x = seq(1, 20, length.out = 20))
fp_search_data$y <- log(fp_search_data$x)^2 +
  sin(seq_len(nrow(fp_search_data))) * 0.01
fp_search_fit <- journey("fp-search", fp_search(fp_search_data, y ~ x, x))
stopifnot(nrow(report_table(fp_search_fit)) == 4L,
          inherits(fp_search_fit$fit, "mstats_fit"))
mfp_data <- data.frame(x = seq(1, 10, length.out = 60))
mfp_data$y <- 1.5 * log(mfp_data$x) + cos(seq_len(nrow(mfp_data))) * .02
mfp_fit <- journey("mfp", mfp(mfp_data, y ~ x, x))
stopifnot(mfp_fit$converged, mfp_fit$table$selected,
          mfp_fit$stats$n == nrow(mfp_data))

# explicit stepwise selection -------------------------------------------------
stepwise_data <- data.frame(x = seq_len(40), z = rep(c(1, 0), 20))
stepwise_data$y <- 2 * stepwise_data$x + sin(stepwise_data$x / 3)
stepwise_fit <- journey("stepwise", stepwise(
  stepwise_data, y ~ x + z, pe = .01
))
stopifnot(identical(stepwise_fit$selected, "x"),
          inherits(stepwise_fit$fit, "mstats_fit"),
          nrow(stepwise_fit$history) == 1L)

# left-truncated count model --------------------------------------------------
tpoisson_data <- data.frame(y = c(1, 1, 2, 2, 3, 4), x = c(-1, -.5, 0, .3, .6, 1))
tpoisson_fit <- journey("tpoisson", tpoisson(tpoisson_data, y ~ x))
tpoisson_n <- predict(tpoisson_fit, type = "n")
stopifnot(length(tpoisson_n) == nrow(tpoisson_data), all(tpoisson_n > 0),
          tpoisson_fit$command == "tpoisson")
set.seed(781)
tnbreg_data <- data.frame(x = rnorm(160))
tnbreg_data$y <- pmax(1, stats::rnbinom(160, size = 1.5,
                                        mu = exp(.3 + .35 * tnbreg_data$x)))
tnbreg_fit <- journey("tnbreg", tnbreg(tnbreg_data, y ~ x))
stopifnot(tnbreg_fit$command == "tnbreg", tnbreg_fit$stats$alpha > 0,
          length(predict(tnbreg_fit, type = "n")) == nrow(tnbreg_data))

# pairwise group means -------------------------------------------------------
pw_data <- data.frame(y = c(1, 2, 2, 4, 5, 7),
                      g = factor(c("a", "a", "b", "b", "c", "c")))
pw_fit <- journey("pwmean", pwmean(pw_data, y, g, mcompare = "bonferroni"))
pw_tab <- report_table(pw_fit)
stopifnot(nrow(pw_tab) == 3L,
          isTRUE(all.equal(pw_tab$estimate[1], 1.5)))
pw_groups <- pwmean(pw_data, y, g, display = "groups", sort = TRUE)
stopifnot(all(nzchar(pw_groups$means$groups)))
pw_model <- regress(pw_data, y ~ g)
pw_compare <- journey("pwcompare", pwcompare(pw_model, g, mcompare = "tukey"))
stopifnot(nrow(report_table(pw_compare)) == 3L)

# binary forecast evaluation -------------------------------------------------
brier_data <- data.frame(
  outcome = c(0, 0, 1, 1, 0, 1),
  forecast = c(.1, .2, .7, .8, .4, .6)
)
brier_fit <- journey("brier", brier(brier_data, outcome, forecast, group = 3))
brier_table <- report_table(brier_fit)
stopifnot(isTRUE(all.equal(brier_table$brier,
                           mean((brier_data$outcome - brier_data$forecast)^2))),
          isTRUE(all.equal(brier_table$oiv,
                           mean(brier_data$outcome) *
                             (1 - mean(brier_data$outcome)))))

# interval-censored survival regression ------------------------------------
set.seed(714)
stintreg_data <- data.frame(x = stats::rnorm(90))
stintreg_event <- stats::rweibull(
  90, shape = 1.3, scale = exp(2 + .35 * stintreg_data$x)
)
stintreg_data$lower <- stintreg_event
stintreg_data$upper <- stintreg_event
stintreg_data$upper[stintreg_data$x > .5] <- NA_real_
stintreg_fit <- journey("stintreg", stintreg(
  stintreg_data, lower, upper, x, distribution = "weibull"
))
stopifnot(stintreg_fit$command == "stintreg",
          length(predict(stintreg_fit)) == nrow(stintreg_data),
          stintreg_fit$stats$right_censored == sum(stintreg_data$x > .5))

if (requireNamespace("icenReg", quietly = TRUE)) {
  set.seed(715)
  stintcox_data <- data.frame(x = stats::rnorm(100))
  stintcox_event <- stats::rweibull(
    100, shape = 1.2, scale = exp(2 + .25 * stintcox_data$x)
  )
  stintcox_data$lower <- stintcox_event * .8
  stintcox_data$upper <- stintcox_event * 1.2
  stintcox_data$upper[stintcox_data$x > .5] <- NA_real_
  stintcox_fit <- journey("stintcox", stintcox(
    stintcox_data, lower, upper, x, bs_samples = 0L
  ))
  stopifnot(stintcox_fit$command == "stintcox",
            length(predict(stintcox_fit)) == nrow(stintcox_data))
} else {
  cat("\n## stintcox\nSKIP: optional package 'icenReg' is not installed\n")
}

if (requireNamespace("metafor", quietly = TRUE)) {
  journey("meta-trimfill", meta_trimfill(
    meta_set(meta_moderators, yi, sei, study), model = "random",
    estimator = "L0", side = "left"
  ))
} else {
  cat("\n## meta-trimfill\nSKIP: optional package 'metafor' is not installed\n")
}

cat("\nAll journeys completed\n")

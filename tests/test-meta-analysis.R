library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

test("meta_set stores study effects and filters incomplete rows", {
  d <- data.frame(id = c("A", "B", "C"), effect = c(0.2, NA, -0.1),
                  stderr = c(0.1, 0.2, 0.05))
  x <- meta_set(d, effect, stderr, id, measure = "GEN")
  ok(inherits(x, "mstats_meta_data"), nrow(report_table(x)) == 2L,
     report_stats(x)$studies == 2L, report_stats(x)$excluded == 1L,
     identical(report_table(x)$study, c("A", "C")),
     identical(as.data.frame(x), report_table(x)))
})

test("meta_esize computes binary effects", {
  d <- data.frame(id = c("A", "B"), e1 = c(10, 0), n1 = c(100, 50),
                  e0 = c(20, 5), n0 = c(100, 50))
  rr <- meta_esize(d, "RR", id, e1, n1, e0, n0)
  expected <- log((10 / 100) / (20 / 100))
  ok(near(report_table(rr)$yi[1], expected),
     near(report_table(rr)$sei[1], sqrt(1 / 10 - 1 / 100 + 1 / 20 - 1 / 100)),
     is.finite(report_table(rr)$sei[2]))

  or <- meta_esize(d[1, ], "OR", id, e1, n1, e0, n0)
  ok(near(report_table(or)$yi, log((10 * 80) / (90 * 20))))

  rd <- meta_esize(d[1, ], "RD", id, e1, n1, e0, n0)
  ok(near(report_table(rd)$yi, -0.1),
     near(report_table(rd)$sei, sqrt(.1 * .9 / 100 + .2 * .8 / 100)))
})

test("meta_esize computes continuous effects", {
  d <- data.frame(id = "A", m1 = 12, s1 = 3, n1 = 30,
                  m0 = 10, s0 = 4, n0 = 28)
  md <- meta_esize(d, "MD", id, n1 = n1, mean1 = m1, sd1 = s1,
                   n0 = n0, mean0 = m0, sd0 = s0)
  ok(near(report_table(md)$yi, 2),
     near(report_table(md)$sei, sqrt(3^2 / 30 + 4^2 / 28)))
  smd <- meta_esize(d, "SMD", id, n1 = n1, mean1 = m1, sd1 = s1,
                    n0 = n0, mean0 = m0, sd0 = s0)
  df <- 30 + 28 - 2
  pooled <- sqrt((29 * 9 + 27 * 16) / df)
  d <- 2 / pooled
  correction_j <- 1 - 3 / (4 * df - 1)
  g <- (1 - 3 / (4 * df - 1)) * 2 / pooled
  variance_g <- correction_j^2 * (1 / 30 + 1 / 28 + d^2 / (2 * (30 + 28)))
  ok(near(report_table(smd)$yi, g),
     near(report_table(smd)$sei, sqrt(variance_g)),
     report_stats(smd)$measure == "SMD")
})

test("meta_summarize pools effects and reports heterogeneity", {
  d <- data.frame(study = c("A", "B", "C"), yi = c(0.2, 0.4, -0.1),
                  sei = c(0.1, 0.2, 0.15))
  x <- meta_set(d, yi, sei, study)
  common <- meta_summarize(x, model = "common")
  w <- 1 / d$sei^2
  pooled <- sum(w * d$yi) / sum(w)
  q <- sum(w * (d$yi - pooled)^2)
  ok(near(report_table(common)$estimate, pooled),
     near(report_table(common)$se, sqrt(1 / sum(w))),
     near(report_stats(common)$Q, q),
     near(report_stats(common)$I2, 100 * max(0, (q - 2) / q)),
     nrow(common$studies) == 3L)
  random <- meta_summarize(x, model = "random", method = "DL",
                           prediction = TRUE)
  tau2 <- max(0, (q - 2) / (sum(w) - sum(w^2) / sum(w)))
  wr <- 1 / (d$sei^2 + tau2)
  ok(near(report_stats(random)$tau2, tau2),
     near(report_table(random)$estimate, sum(wr * d$yi) / sum(wr)),
     is.finite(report_table(random)$prediction_lower),
     is.finite(report_table(random)$prediction_upper))
  reml <- meta_summarize(x)
  ok(report_stats(reml)$tau2 >= 0,
     report_stats(reml)$model == "random")
})

if (requireNamespace("ggplot2", quietly = TRUE)) {
  test("meta plots return customizable data-backed ggplot objects", {
    d <- data.frame(study = c("A", "B", "C"), yi = c(0.2, 0.4, -0.1),
                    sei = c(0.1, 0.2, 0.15))
    x <- meta_summarize(meta_set(d, yi, sei, study), model = "random",
                        method = "DL")
    forest <- meta_forestplot(x)
    funnel <- meta_funnelplot(x, contours = TRUE)
    ok(inherits(forest, "ggplot"), nrow(forest$data) == 4L,
       sum(forest$data$pooled) == 1L,
       inherits(funnel, "ggplot"), nrow(funnel$data) == 3L,
       length(funnel$layers) == 3L)
  })
}

test("meta_regress matches inverse-variance weighted least squares", {
  d <- data.frame(study = paste0("S", 1:6), yi = c(.1, .3, .5, .7, .8, 1),
                  sei = c(.1, .2, .15, .18, .12, .2),
                  moderator = c(0, 0, 1, 1, 2, 2))
  x <- meta_set(d, yi, sei, study)
  fit <- meta_regress(x, ~ moderator, model = "common")
  expected <- stats::lm(yi ~ moderator, data = d, weights = 1 / sei^2)
  design <- stats::model.matrix(~ moderator, data = d)
  expected_se <- sqrt(diag(solve(crossprod(
    design, design * (1 / d$sei^2)
  ))))
  actual <- report_table(fit)
  ok(near(actual$estimate, stats::coef(expected)),
     near(actual$se, expected_se),
     report_stats(fit)$residual_Q_df == nrow(d) - length(stats::coef(expected)))
  random <- meta_regress(x, ~ moderator)
  ok(report_stats(random)$tau2 >= 0,
     nrow(report_table(random)) == 2L)
})

test("meta_bias returns Egger and Begg small-study tests", {
  d <- data.frame(study = paste0("S", 1:8),
                  yi = c(.05, .1, .18, .25, .4, .5, .75, .9),
                  sei = c(.08, .1, .12, .14, .18, .2, .22, .25))
  x <- meta_set(d, yi, sei, study)
  egger <- meta_bias(x, test = "egger", model = "common")
  w <- 1 / d$sei^2
  design <- cbind(1, d$sei)
  beta <- solve(crossprod(design, design * w),
                crossprod(design, w * d$yi))
  ok(near(report_table(egger)$estimate[2], beta[2]),
     is.finite(report_stats(egger)$p),
     report_stats(egger)$test == "Egger")
  begg <- meta_bias(x, test = "begg")
  ok(is.finite(report_stats(begg)$estimate),
     is.finite(report_stats(begg)$p), report_stats(begg)$test == "Begg")
  expect_error_like(meta_bias(meta_set(d[1:2, ], yi, sei, study),
                              test = "begg"), "at least three studies")
})

if (requireNamespace("metafor", quietly = TRUE)) {
  test("pooling and meta-regression agree with metafor", {
    d <- data.frame(study = paste0("S", 1:8),
                    yi = c(.05, .1, .18, .25, .4, .5, .75, .9),
                    sei = c(.08, .1, .12, .14, .18, .2, .22, .25),
                    moderator = c(0, 0, 1, 1, 1, 2, 2, 2))
    x <- meta_set(d, yi, sei, study)
    near_reference <- function(a, b) {
      isTRUE(all.equal(a, b, tolerance = 1e-5, check.attributes = FALSE))
    }
    pooled <- meta_summarize(x, model = "random", method = "REML")
    reference <- metafor::rma.uni(yi = d$yi, vi = d$sei^2, method = "REML")
    ok(near_reference(report_stats(pooled)$tau2, reference$tau2),
       near_reference(report_table(pooled)$estimate,
                      as.numeric(coef(reference))),
       near_reference(report_table(pooled)$se, reference$se),
       near_reference(report_table(pooled)$lower, reference$ci.lb),
       near_reference(report_table(pooled)$upper, reference$ci.ub))

    regression <- meta_regress(x, ~ moderator, model = "random",
                              method = "REML")
    reference_reg <- metafor::rma.uni(
      yi = d$yi, vi = d$sei^2, mods = ~ moderator, data = d, method = "REML"
    )
    ok(near_reference(report_stats(regression)$tau2, reference_reg$tau2),
       near_reference(report_table(regression)$estimate,
                      as.numeric(coef(reference_reg))),
       near_reference(report_table(regression)$se, reference_reg$se))

    egger <- meta_bias(x, test = "egger")
    reference_egger <- metafor::regtest(reference, predictor = "sei",
                                        model = "rma")
    ok(near_reference(report_stats(egger)$tau2,
                      as.numeric(reference_egger$fit$tau2)),
       near_reference(report_stats(egger)$estimate,
                      as.numeric(reference_egger$fit$beta[2])),
       near_reference(report_stats(egger)$se,
                      as.numeric(reference_egger$fit$se[2])),
       near_reference(report_stats(egger)$p, reference_egger$pval))
  })

  test("meta_trimfill labels augmented studies", {
    d <- data.frame(study = paste0("S", 1:8),
                    yi = c(.05, .1, .18, .25, .4, .5, .75, .9),
                    sei = c(.08, .1, .12, .14, .18, .2, .22, .25))
    x <- meta_trimfill(meta_set(d, yi, sei, study), model = "random",
                       estimator = "L0", side = "left")
    ok(inherits(x, "mstats_meta_trimfill"),
       report_stats(x)$studies_observed == 8L,
       report_stats(x)$studies_imputed == sum(x$studies$imputed),
       all(grepl("^Imputed ", x$studies$study[x$studies$imputed])))
  })
}

test("meta-analysis validates effect inputs", {
  d <- data.frame(yi = 1, sei = 0)
  expect_error_like(meta_set(d, yi, sei), "greater than zero")
  d <- data.frame(e1 = 4, n1 = 3, e0 = 1, n0 = 5)
  expect_error_like(meta_esize(d, "RR", event1 = e1, n1 = n1,
                               event0 = e0, n0 = n0), "event counts")
})

test("meta_update stores defaults without changing the source object", {
  d <- data.frame(study = c("A", "B", "C"), yi = c(-.1, .2, .5),
                  sei = c(.1, .15, .2))
  x <- meta_set(d, yi, sei, study)
  updated <- meta_update(x, model = "common", method = "DL", level = 90,
                         effect_label = "Generic effect")
  settings <- meta_query(updated)
  summary <- meta_summarize(updated)
  ok(x$model == "random", x$level == 95,
     updated$model == "common", updated$method == "DL",
     settings$value[match("effect_label", settings$setting)] ==
       "Generic effect",
     report_stats(summary)$model == "common",
     report_stats(summary)$level == 90,
     report_table(summary)$measure == "Generic effect")
})

test("meta_subgroup pools groups and tests between-group heterogeneity", {
  d <- data.frame(study = paste0("S", 1:6),
                  yi = c(.1, .2, .15, .7, .8, .75),
                  sei = rep(.1, 6), group = factor(rep(c("A", "B"), each = 3)))
  x <- meta_set(d, yi, sei, study)
  result <- meta_subgroup(x, group, model = "common")
  tab <- report_table(result)
  ok(nrow(tab) == 2L, tab$group[1] == "A", tab$group[2] == "B",
     near(tab$estimate, c(.15, .75)),
     report_stats(result)$Q_between_df == 1L,
     report_stats(result)$Q_between > 0,
     is.finite(report_stats(result)$Q_between_p))
})

finish()

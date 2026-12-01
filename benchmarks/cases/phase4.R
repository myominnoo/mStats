# Statistical tests: printed output from Stata's reference manual.

cells <- function(x, row, columns = c("mean", "se", "sd", "lower", "upper")) {
  unlist(x$table[x$table$variable == row, columns])
}

block("ttest-1", "ttest", "[R] ttest, examples 1-3", {
  x <- ttest(stata_data("auto"), mpg, mu = 20)
  stata("one sample", c("21.2973", ".6725511", "5.785503", "19.9569",
                        "22.63769"), cells(x, "mpg"))
  stata("t", c("1.9289", "73", "0.9712", "0.0576", "0.0288"),
        unlist(x$stats[c("t", "df", "p_lower", "p", "p_upper")]))
  d <- stata_data("fuel3")
  x <- ttest(d, mpg, by = treated)
  stata("combined", c("21.875", ".6264476", "3.068954", "20.57909",
                      "23.17091"), cells(x, "Combined"))
  stata("diff", c("-1.75", "1.225518", "-4.291568", ".7915684"),
        cells(x, "diff", c("mean", "se", "lower", "upper")))
  stata("t equal", c("-1.4280", "22", "0.0837", "0.1673", "0.9163"),
        unlist(x$stats[c("t", "df", "p_lower", "p", "p_upper")]))
  x <- ttest(d, mpg, by = treated, welch = TRUE)
  stata("welch", c("-4.28369", ".7836902"),
        cells(x, "diff", c("lower", "upper")))
  stata("welch df", c("23.2465", "0.1666"), c(x$stats$df, x$stats$p))
})

block("ttest-2", "ttest", "[R] ttest, examples 4-7", {
  d <- stata_data("fuel")
  x <- ttest(d, mpg1, mpg2)
  stata("paired diff", c("-1.75", ".7797144", "2.70101", "-3.46614",
                         "-.0338602"), cells(x, "diff"))
  stata("paired t", c("-2.2444", "11", "0.0463"),
        unlist(x$stats[c("t", "df", "p")]))
  x <- ttest(d, mpg1, mpg2, unpaired = TRUE)
  stata("unpaired t", c("-1.4280", "22"), unlist(x$stats[c("t", "df")]))
  x <- ttesti(24, 62.6, 15.8, 75)
  stata("immediate", c("62.6", "3.225161", "15.8", "55.92825", "69.27175"),
        cells(x, "x"))
  stata("immediate t", c("-3.8448", "0.0008"), c(x$stats$t, x$stats$p))
  x <- ttesti(20, 20, 5, 32, 15, 4)
  stata("two immediate", c("5", "1.256135", "2.476979", "7.523021"),
        cells(x, "diff", c("mean", "se", "lower", "upper")))
  stata("two immediate t", c("3.9805", "50"), c(x$stats$t, x$stats$df))
})

block("prtest-1", "prtest", "[R] prtest, examples 1, 2, 5 and 6", {
  x <- prtest(stata_data("auto"), foreign, p = 0.4)
  stata("one", c(".2972973", ".0531331", ".1931583", ".4014363"),
        cells(x, "foreign", c("mean", "se", "lower", "upper")))
  stata("z", c("-1.8034", "0.0357", "0.0713", "0.9643"),
        unlist(x$stats[c("z", "p_lower", "p", "p_upper")]))
  x <- prtest(stata_data("cure"), cure1, cure2)
  stata("diff", c("-.1918644", ".0920245", "-.372229", "-.0114998"),
        cells(x, "diff", c("mean", "se", "lower", "upper")))
  stata("two z", c(".0931155", "-2.0605", "0.0394"),
        c(x$stats$se_null, x$stats$z, x$stats$p))
  x <- prtesti(50, 0.52, 0.70)
  stata("immediate", c("-2.7775", "0.0055"), c(x$stats$z, x$stats$p))
  x <- prtesti(30, 0.4, 45, 0.67)
  stata("immediate two", c("-.27", ".1136368", "-.4927241", "-.0472759"),
        cells(x, "diff", c("mean", "se", "lower", "upper")))
  stata("immediate two z", c("-2.3088", "0.0210"), c(x$stats$z, x$stats$p))
})

block("ranksum-1", "ranksum", "[R] ranksum, example 1", {
  x <- ranksum(stata_data("fuel2"), mpg, by = treat)
  stata("rank sums", c("128", "172", "300"), x$table$rank_sum)
  stata("variances", c("300.00", "-4.04", "295.96"),
        unlist(x$stats[c("var_unadjusted", "var_ties", "var_adjusted")]))
  stata("test", c("-1.279", "0.2010", "0.2117"),
        unlist(x$stats[c("z", "p", "p_exact")]))
})

block("signrank-1", "signrank", "[R] signrank, example 1", {
  x <- signrank(stata_data("fuel"), mpg1, mpg2)
  stata("rank sums", c("13.5", "63.5", "1", "78"), x$table$rank_sum)
  stata("variances", c("162.50", "-1.62", "-0.25", "160.62"),
        unlist(x$stats[c("var_unadjusted", "var_ties", "var_zeros",
                         "var_adjusted")]))
  stata("test", c("-1.973", "0.0485", "0.0479"),
        unlist(x$stats[c("z", "p", "p_exact")]))
})

block("oneway-1", "oneway", "[R] oneway, examples 1-5", {
  d <- stata_data("apple")
  x <- oneway(d, weight, treatment, tabulate = TRUE, bonferroni = TRUE,
              scheffe = TRUE, sidak = TRUE)
  stata("SS", c("5295.54433", "493.591667", "5789.136"), x$table$ss)
  stata("MS", c("1765.18144", "82.2652778", "643.237333"), x$table$ms)
  stata("F", c("21.46", "0.0013"), c(x$table$F[1], x$table$p[1]))
  stata("Bartlett", c("1.3900", "0.708"),
        c(x$bartlett$chi2, x$bartlett$p))
  stata("means", c("111.9", "52.733333", "78.65", "77.5", "80.62"),
        x$summary$mean)
  stata("sds", c("6.7535176", "5.3928966", "11.667262", "14.424978",
                 "25.362124"), x$summary$sd)
  pairs <- function(method) x$comparisons[x$comparisons$method == method, ]
  stata("differences", c("-59.1667", "-33.25", "25.9167", "-34.4", "24.7667",
                         "-1.15"), pairs("bonferroni")$difference)
  stata("bonferroni", c("0.001", "0.042", "0.122", "0.036", "0.146", "1.000"),
        pairs("bonferroni")$p)
  stata("scheffe", c("0.001", "0.039", "0.101", "0.034", "0.118", "0.999"),
        pairs("scheffe")$p)
  stata("sidak", c("0.001", "0.041", "0.116", "0.035", "0.137", "1.000"),
        pairs("sidak")$p)
})

block("anova-1", "anova_model", "[R] anova, examples 1-4", {
  x <- anova_model(stata_data("apple"), weight ~ treatment)
  stata("one-way SS", c("5295.5443", "5295.5443", "493.59167", "5789.136"),
        x$table$ss)
  stata("one-way fit", c("0.9147", "9.07002", "0.8721"),
        unlist(x$stats[c("r2", "root_mse", "r2_adjusted")]))
  d <- stata_data("systolic")
  x <- anova_model(d, systolic ~ drug * disease)
  stata("two-way SS", c("4259.3385", "2997.4719", "415.87305", "707.26626",
                        "5080.8167", "9340.1552"), x$table$ss)
  stata("two-way F", c("3.51", "9.05", "1.88", "1.07"), x$table$F[1:4])
  stata("two-way p", c("0.0013", "0.0001", "0.1637", "0.3958"),
        x$table$p[1:4])
  y <- anova_model(d[!(d$drug == 1 & d$disease == 1), ],
                   systolic ~ drug * disease)
  stata("empty cell SS", c("3527.959", "2686.5783", "327.7926", "703.0076",
                           "4233.4833", "7761.4423"), y$table$ss)
  z <- anova_model(d, systolic ~ disease * drug, sequential = TRUE)
  stata("sequential SS", c("4259.3385", "488.63938", "3063.4329",
                           "707.26626"), z$table$ss[1:4])
  m <- stata_data("manuf")
  w <- anova_model(m, yield ~ temperature * chemical * method)
  named <- c("Model", "temperature", "chemical", "temperature#chemical",
             "method")
  stata("three-way", c("200.75", "30.5", "12.25", "24.5", "42.25"),
        w$table$ss[match(named, w$table$source)])
})

block("correlate-1", "correlate", "[R] correlate, examples 1-3", {
  d <- stata_data("census13")
  x <- correlate(d, mrgrate, dvcrate, medage)
  stata("correlations", c("1.0000", "0.7700", "1.0000", "-0.0177",
                          "-0.2229", "1.0000"), x$table$value)
  x <- correlate(d, mrgrate, dvcrate, medage, covariance = TRUE)
  stata("covariances", c(".000662", ".000063", "1.0e-05", "-.000769",
                         "-.001191", "2.86775"), x$table$value)
  a <- stata_data("auto1")
  x <- pwcorr(a, mpg, price, rep78, foreign)
  off <- x$table$row != x$table$column
  stata("pairwise", c("-0.4594", "0.3739", "0.0066", "0.3613", "0.0487",
                      "0.5922"), x$table$value[off])
  stata("pairwise p", c("0.0000", "0.0016", "0.9574", "0.0016", "0.6802",
                        "0.0000"), x$table$p[off])
  stata("pairwise obs", c("74", "69", "69", "74", "74", "69"),
        x$table$obs[off])
})

block("ci-1", "ci_means", "[R] ci, examples 1-5, 11-12", {
  d <- stata_data("auto")
  x <- ci_means(d, mpg, price, level = 95)
  stata("means", c("21.2973", "6165.257"), x$table$estimate)
  stata("se", c(".6725511", "342.8719"), x$table$se)
  stata("limits", c("19.9569", "5481.914", "22.63769", "6848.6"),
        c(x$table$lower, x$table$upper))
  x <- ci_means(d, mpg, price, level = 99)
  stata("99%", c("19.51849", "5258.405", "23.07611", "7072.108"),
        c(x$table$lower, x$table$upper))
  x <- ci_means(stata_data("petri"), count, poisson = TRUE)
  stata("Poisson", c("36", "2.333333", ".2545875", "1.861158", "2.888825"),
        unlist(x$table[c("obs", "estimate", "se", "lower", "upper")]))
  x <- ci_means(stata_data("petri"), count, exposure = area)
  stata("exposure", c("3", "28", "3.055051", "22.3339", "34.66591"),
        unlist(x$table[c("obs", "estimate", "se", "lower", "upper")]))
  x <- ci_means(stata_data("petrinone"), count, poisson = TRUE)
  stata("no events", ".1024689", x$table$upper)
  x <- cii_means(166, 19509, 4379)
  stata("immediate", c("339.8763", "18837.93", "20180.07"),
        unlist(x$table[c("se", "lower", "upper")]))
  x <- cii_means(1, 27, poisson = TRUE)
  stata("immediate Poisson", c("5.196152", "17.79317", "39.28358"),
        unlist(x$table[c("se", "lower", "upper")]))
})

block("ci-2", "ci_proportions", "[R] ci, examples 6-8, 13", {
  d <- stata_data("promo")
  expected <- list(exact = c(".0123485", ".3169827"),
                   wilson = c(".0278665", ".3010336"),
                   agresti = c(".0156562", ".3132439"),
                   jeffreys = c(".0213725", ".2838533"))
  for (method in names(expected)) {
    x <- do.call(ci_proportions, c(list(d), stats::setNames(list(TRUE),
                                                            method)))
    stata(method, expected[[method]], unlist(x$table[c("lower", "upper")]))
    stata(paste(method, "se"), ".067082", x$table$se)
  }
  x <- ci_proportions(stata_data("promonone"))
  stata("none", ".1684335", x$table$upper)
  x <- cii_proportions(10, 1, level = 99)
  stata("immediate", c(".0948683", ".0005011", ".5442871"),
        unlist(x$table[c("se", "lower", "upper")]))
})

block("ci-3", "ci_variances", "[R] ci, examples 9, 10, 14, 15", {
  d <- stata_data("peas_normdist")
  stata("variance", c(".3888409", ".1699823", "1.610708"), unlist(
    ci_variances(d, weight)$table[c("estimate", "lower", "upper")]))
  stata("sd", c(".6235711", ".4122891", "1.269137"), unlist(
    ci_variances(d, weight, sd = TRUE)$table[c("estimate", "lower",
                                               "upper")]))
  stata("Bonett", c(".3997041", "1.288498"), unlist(
    ci_variances(d, weight, sd = TRUE, bonett = TRUE)$table[c("lower",
                                                              "upper")]))
  t <- stata_data("peas_tdist")
  stata("Bonett t", c("1.137505", "5.772519"), unlist(
    ci_variances(t, weight, sd = TRUE, bonett = TRUE)$table[c("lower",
                                                              "upper")]))
  stata("immediate", c(".2680047", "1.243621"), unlist(
    cii_variances(15, 0.5)$table[c("lower", "upper")]))
  stata("immediate sd", c(".3851877", "1.022342"), unlist(
    cii_variances(10, 0.56, sd = TRUE)$table[c("lower", "upper")]))
  stata("immediate Bonett", c(".2689449", "1.45029"), unlist(
    cii_variances(10, 0.56, 5, sd = TRUE, bonett = TRUE)$table[
      c("lower", "upper")]))
})

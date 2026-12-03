# Held-out checks: printed manual examples that were NOT looked at to build or
# adjust any command. They were written after all commands were finished, as a
# fairer measure of agreement than the development cases.

cols <- c("estimate", "se", "lower", "upper")
pick <- function(fit, term) unlist(fit$table[fit$table$term == term, cols])

block("hold-tabodds", "tabodds", "[R] Epitab, odds by age group", {
  x <- tabodds(stata_data("bdesop"), case, agegrp, weight = freq)
  stata("odds", c("0.00870", "0.04737", "0.27545", "0.45783", "0.51887",
                  "0.41935"), x$table$odds)
  stata("lower", c("0.00121", "0.02427", "0.19875", "0.34899", "0.37463",
                   "0.21944"), x$table$lower)
  stata("upper", c("0.06226", "0.09244", "0.38175", "0.60061", "0.71864",
                   "0.80138"), x$table$upper)
  stata("tests", c("96.94", "83.37"), x$stats$chi2)
})

block("hold-mhodds", "mhodds", "[R] Epitab, tobacco by alcohol", {
  x <- mhodds(stata_data("bdesop"), case, tobacco, agegrp, by = alcohol,
              weight = freq)
  stata("odds ratios", c("2.420650", "1.427713", "1.472218", "1.214815",
                         "1.553437"), x$table$odds_ratio)
  stata("chi2", c("15.61", "5.75", "3.38", "0.59", "20.07"), x$table$chi2)
  stata("lower", c("1.56121", "1.06717", "0.97483", "0.73876", "1.281160"),
        x$table$lower)
  stata("upper", c("3.75320", "1.91007", "2.22339", "1.99763", "1.883580"),
        x$table$upper)
  stata("homogeneity", c("5.26", "0.1540"), unlist(x$stats[c("chi2", "p")]))
})

block("hold-ttest", "ttest", "[R] ttest, example 5 (census)", {
  d <- stata_data("census")
  x <- ttest(d[d$region %in% c(1, 4), ], medage, by = region)
  t <- x$table
  stata("means", c("31.23333", "28.28462", "29.49091", "2.948718"), t$mean)
  stata("standard errors", c(".3411581", ".4923577", ".4473059", ".6590372"),
        t$se)
  stata("t", c("4.4743", "20", "0.0002"),
        unlist(x$stats[c("t", "df", "p")]))
})

block("hold-oneway", "oneway", "[R] ttest, oneway on census", {
  x <- oneway(stata_data("census"), medage, region)
  stata("SS", c("46.3961903", "94.1237947", "140.519985"), x$table$ss)
  stata("F", c("7.56", "0.0003"), c(x$table$F[1], x$table$p[1]))
  stata("Bartlett", c("10.5757", "0.014"), c(x$bartlett$chi2, x$bartlett$p))
})

block("hold-regress", "regress", "[R] regress, no constant with a factor", {
  d <- stata_data("auto")
  d$domestic <- as.numeric(d$foreign == 0)
  d$imported <- as.numeric(d$foreign == 1)
  x <- regress(d, weight, length, domestic, imported, noconstant = TRUE)
  stata("fit", c("3802.03", "0.9938", "0.9936", "250.25"),
        unlist(x$stats[c("f", "r2", "r2_adjusted", "root_mse")]))
  stata("length", c("31.44455", "1.601234", "28.25178", "34.63732"),
        pick(x, "length"))
  stata("domestic", c("-2850.25", "315.9691", "-3480.274", "-2220.225"),
        pick(x, "domestic"))
})

block("hold-poisson", "poisson_reg", "[R] poisson, example 1b", {
  d <- stata_data("airline")
  d$lnN <- single(log(d$n))
  x <- poisson_reg(d, injuries, XYZowned, lnN)
  stata("model", c("19.15", "0.0001", "-22.332276", "0.3001"),
        unlist(x$stats[c("chi2", "p", "ll", "r2_pseudo")]))
  stata("owned", c(".6840667", ".3895877", "-.0795111", "1.447645"),
        pick(x, "XYZowned"))
  stata("lnN", c("1.424169", ".3725155", ".6940517", "2.154285"),
        pick(x, "lnN"))
})

block("hold-mlogit", "mlogit", "[R] mlogit, base outcome 2", {
  x <- mlogit(stata_data("sysdsn1"), insure, nonwhite, base = 2)
  stata("uninsured constant", c("-1.754019", ".1805145", "-2.107821",
                                "-1.400217"), pick(x, "3:(Intercept)"))
})

block("hold-glm", "glm_reg", "[R] glm, beetle mortality", {
  x <- glm_reg(stata_data("beetle"), r ~ factor(beetle) + ldose,
               family = "binomial", trials = n, link = "cloglog")
  stata("fit", c("24", "20", "73.76505595", "71.8901173", "-76.945645"),
        unlist(x$stats[c("n", "df_deviance", "deviance", "pearson", "ll")]))
})

block("hold-margins", "margins", "[R] margins, interaction without age", {
  d <- stata_data("margex")
  fit <- logistic(d, outcome ~ factor(sex) * factor(group))
  x <- margins(fit, sex, group)
  stata("margins", c(".1561738", ".1983749", ".3211001", ".1152127",
                     ".0265018"), x$table$estimate)
  stata("standard errors", c(".0132774", ".0101546", ".0176403", ".0099854",
                             ".0109802"), x$table$se)
})

block("hold-sts", "sts_test", "[ST] sts test, first stratum", {
  d <- stata_data("stan3")
  d <- d[d$year <= 69, ]
  x <- sts_test(stset(d, t1, failure = died, id = id), posttran)
  stata("expected", c("13.59", "17.41"), x$table$expected)
  stata("test", c("0.03", "0.8558"), unlist(x$stats[c("chi2", "p")]))
})

block("hold-stcox", "stcox", "[ST] stcox, rescaled age", {
  d <- stata_data("drugtr")
  d$age <- single(d$age / 5)
  x <- stcox(stset(d, studytime, failure = died), drug, age)
  stata("age", c("1.764898", ".3290196", "1.224715", "2.543338"),
        pick(x, "age"))
  stata("log likelihood", "-83.323544", x$stats$ll)
})

block("hold-summ", "summ", "[R] summarize, by foreign", {
  x <- summ(dplyr::group_by(stata_data("auto2"), foreign), mpg, weight)$table
  stata("means", c("19.82692", "3317.115", "24.77273", "2315.909"), x$mean)
  stata("sds", c("4.743297", "695.3637", "6.611187", "433.0035"), x$sd)
})

block("hold-tab", "tab", "[R] tabulate twoway, row percentages", {
  x <- tab(dplyr::group_by(stata_data("citytemp2"), agecat), region, row = TRUE)$table
  stata("row percent", c("27.71", "50.00", "22.29", "57.04", "32.39",
                         "10.56", "55.60", "27.20", "17.20", "62.50", "28.52",
                         "8.98"), x$row_percent)
})

block("hold-correlate", "correlate", "[R] correlate, all variables", {
  x <- correlate(stata_data("census13"), brate, pop, medage, division)
  stata("correlations", c("1.0000", "-0.2830", "1.0000", "-0.8800", "0.3294",
                          "1.0000", "0.6356", "-0.1081", "-0.5207", "1.0000"),
        x$table$value)
})

block("hold-ci", "ci_proportions", "[R] ci, foreign cars", {
  x <- ci_proportions(stata_data("auto"), foreign)
  stata("interval", c(".2972973", ".0531331", ".196584", ".4148353"),
        unlist(x$table[c("estimate", "se", "lower", "upper")]))
})

block("hold-logit", "logit", "[R] lincom, underlying logit model", {
  x <- logit(stata_data("lbw3"),
             low ~ age + lwd + factor(race) + smoke + ptd + ht + ui)
  stata("model", c("37.12", "-98.777998", "0.1582"),
        unlist(x$stats[c("chi2", "ll", "r2_pseudo")]))
  stata("lwd", c(".8420615", ".4055338", ".0472299", "1.636893"),
        pick(x, "lwd"))
  stata("ptd", c("1.281678", ".4621157", ".3759478", "2.187408"),
        pick(x, "ptd"))
})

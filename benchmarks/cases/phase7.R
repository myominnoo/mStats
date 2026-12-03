# Model checking: printed output from [R] logistic postestimation (lbw data).

lbw_fit <- function() {
  d <- stata_data("lbw")
  logistic(d, low ~ age + lwt + factor(race) + smoke + ptl + ht + ui)
}

block("gof-1", "estat_gof", "[R] logistic postestimation, estat gof", {
  x <- estat_gof(lbw_fit())
  stata("covariate patterns", "182", x$stats$patterns)
  stata("Pearson chi2, df, p", c("179.24", "173", "0.3567"),
        c(x$stats$chi2, x$stats$df, x$stats$p))
})

block("gof-2", "estat_gof", "[R] logistic postestimation, Hosmer-Lemeshow", {
  x <- estat_gof(lbw_fit(), group = 10, table = TRUE)
  stata("HL chi2, df, p", c("9.65", "8", "0.2904"),
        c(x$stats$chi2, x$stats$df, x$stats$p))
  same_as("group totals", c(rep(19, 9), 18), x$table$total)
})

block("classification-1", "estat_classification",
      "[R] logistic postestimation, estat classification", {
  x <- estat_classification(lbw_fit())
  stata("counts", c("21", "12", "38", "118"),
        c(x$counts[1, 1], x$counts[1, 2], x$counts[2, 1], x$counts[2, 2]))
  stata("sensitivity, specificity, correct", c("35.59", "90.77", "73.54"),
        x$table$percent[match(c("Sensitivity", "Specificity",
                                "Correctly classified"), x$table$statistic)])
})

block("lroc-1", "lroc", "[R] logistic postestimation, lroc", {
  x <- lroc(lbw_fit(), nograph = TRUE)
  stata("area", "0.7462", x$area)
})

block("vif-1", "estat_vif", "[R] regress postestimation, estat vif", {
  d <- stata_data("auto")
  x <- estat_vif(regress(d, price ~ mpg + rep78 + trunk + headroom + length +
                           turn + displacement + gear_ratio))
  same_as("order", c("length", "displacement", "turn", "gear_ratio", "mpg",
                     "trunk", "headroom", "rep78"), x$table$variable)
  stata("VIF", c("8.22", "6.50", "4.85", "3.45", "3.03", "2.88", "1.80",
                 "1.46"), x$table$vif)
  stata("1/VIF", c("0.121614", "0.153860", "0.205997", "0.290068",
                   "0.330171", "0.347444", "0.554917", "0.686147"),
        1 / x$table$vif)
  stata("mean VIF", "4.02", x$mean)
})

block("ic-1", "estat_ic", "[R] estat ic, example 1", {
  d <- stata_data("sysdsn1")
  x <- estat_ic(mlogit(d, insure, age, male, nonwhite),
                mlogit(d, insure ~ age + male + nonwhite + factor(site)))
  stata("N", c("615", "615"), x$table$n)
  stata("ll(null)", c("-555.8545", "-555.8545"), x$table$ll0)
  stata("ll(model)", c("-545.5833", "-534.3616"), x$table$ll)
  stata("df", c("8", "12"), x$table$df)
  stata("AIC", c("1107.167", "1092.723"), x$table$aic)
  stata("BIC", c("1142.54", "1145.783"), x$table$bic)
})

block("dtable-1", "dtable", "[R] dtable, tests by group (lbw data)", {
  d <- dplyr::group_by(stata_data("lbw"), low)
  x <- dtable(d, age, smoke, ht, factor = ht, test = TRUE,
              continuous_test = "kwallis", total = FALSE)
  t <- x$table
  stata("sample", c("130", "59"), t$n[t$variable == "N"])
  age <- t[t$variable == "age", ]
  stata("age mean", c("23.662", "22.305"), age$mean)
  stata("age SD", c("5.585", "4.511"), age$sd)
  smoke <- t[t$variable == "smoke", ]
  stata("smoke n", c("86", "44", "29", "30"), smoke$n)
  stata("smoke %", c("66.2", "33.8", "49.2", "50.8"), smoke$percent)
  stata("ht %", c("96.2", "3.8", "88.1", "11.9"),
        t$percent[t$variable == "ht"])
  stata("tests", c("0.248", "0.026", "0.036"), x$tests$p)
})

block("phtest-1", "estat_phtest", "[ST] stcox PH-assumption tests, example 2", {
  s <- stset(stata_data("leukemia"), weeks, failure = relapse)
  x <- estat_phtest(stcox(s, ~ factor(treatment1) + factor(wbc3cat)),
                    detail = TRUE)$table
  stata("rho", c("-0.07019", "-0.03223", "0.01682"), x$rho[1:3])
  stata("chi2", c("0.15", "0.03", "0.01", "0.33"), x$chi2)
  stata("p", c("0.6948", "0.8650", "0.9237", "0.9551"), x$p)
  y <- estat_phtest(stcox(s, ~ factor(treatment2) + factor(wbc3cat)),
                    detail = TRUE)$table
  stata("rho, treatment2", c("-0.51672", "-0.09860", "-0.03559"), y$rho[1:3])
  stata("chi2, treatment2", c("10.19", "0.29", "0.04", "10.24"), y$chi2)
  stata("p, treatment2", c("0.0014", "0.5903", "0.8448", "0.0166"), y$p)
})

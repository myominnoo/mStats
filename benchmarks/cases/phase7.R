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

# 4.2.0: specification tests, agreement, ROC analysis, stci and stcrreg,
# against printed output in Stata's [R] and [ST] manuals.

block("linktest-1", "linktest", "[R] linktest, example 1", {
  d <- stata_data("auto")
  x <- linktest(regress(d, mpg ~ weight + displacement + foreign))
  stata("F", "76.75", x$stats$f)
  stata("coefficients", c("-.4127198", ".0338198", "14.00705"),
        x$coefficients[c("_hat", "_hatsq", "(Intercept)")])
  stata("std. err.", c(".6577736", ".015624", "6.713276"),
        x$table$se[match(c("_hat", "_hatsq", "(Intercept)"), x$table$term)])
})

block("linktest-2", "linktest", "[R] linktest, example 3 (logit)", {
  d <- stata_data("auto")
  x <- linktest(logit(d, foreign ~ mpg + weight))
  stata("log likelihood", "-26.615714", x$stats$ll)
  stata("coefficients", c(".8438531", "-.1559115", ".2630557"),
        x$coefficients[c("_hat", "_hatsq", "(Intercept)")])
})

block("ovtest-1", "estat_ovtest", "[R] regress postestimation, example 10", {
  d <- stata_data("auto")
  fit <- regress(d, price ~ weight + factor(foreign) * mpg)
  x <- estat_ovtest(fit)
  stata("F, df", c("7.77", "3", "66"), c(x$stats$f, x$stats$df1, x$stats$df2))
  stata("p", "0.0002", x$stats$p)
  h <- estat_hettest(fit)
  stata("hettest chi2, p", c("6.50", "0.0108"), c(h$stats$chi2, h$stats$p))
  r <- estat_hettest(fit, rhs = TRUE, mtest = "bonferroni")
  stata("rhs chi2", c("15.24", "6.15", "9.04", "6.02"), r$table$chi2)
  stata("rhs adjusted p", c("0.0004", "0.0525", "0.0106", "0.0566"), r$table$p)
  stata("simultaneous", c("15.60", "4", "0.0036"),
        c(r$stats$chi2, r$stats$df, r$stats$p))
})

block("kap-1", "kap", "[R] kappa, examples 1 to 4", {
  d <- stata_data("rate2")
  x <- kap(d, rada, radb)$stats
  stata("unweighted", c("63.53", "30.82", "0.4728", "0.0694", "6.81"),
        c(100 * x$agreement, 100 * x$expected, x$kappa, x$se, x$z))
  w <- kap(d, rada, radb, wgt = "w")$stats
  stata("w", c("86.67", "69.11", "0.5684", "0.0788", "7.22"),
        c(100 * w$agreement, 100 * w$expected, w$kappa, w$se, w$z))
  w2 <- kap(d, rada, radb, wgt = "w2")$stats
  stata("w2", c("94.77", "84.09", "0.6714", "0.1079", "6.22"),
        c(100 * w2$agreement, 100 * w2$expected, w2$kappa, w2$se, w2$z))
  m <- matrix(c(1, .8, 0, 0, .8, 1, 0, 0, 0, 0, 1, .8, 0, 0, .8, 1), 4)
  xm <- kap(d, rada, radb, wgt = m)$stats
  stata("xm", c("80.47", "52.67", "0.5874", "0.0865", "6.79"),
        c(100 * xm$agreement, 100 * xm$expected, xm$kappa, xm$se, xm$z))
})

block("roctab-1", "roctab", "[R] roctab, examples 1 and 2", {
  x <- roctab(stata_data("hanley"), disease, rating, detail = TRUE)
  stata("area", c("109", "0.8932", "0.0307", "0.83295", "0.95339"),
        unlist(x$stats[c("n", "area", "se", "lower", "upper")]))
  t <- x$table
  stata("sensitivity", c("100.00", "94.12", "90.20", "86.27", "64.71", "0.00"),
        100 * t$sensitivity)
  stata("specificity", c("0.00", "56.90", "67.24", "77.59", "96.55", "100.00"),
        100 * t$specificity)
  stata("LR+", c("1.0000", "2.1835", "2.7534", "3.8492", "18.7647"),
        t$lr_positive[1:5])
})

block("roccomp-1", "roccomp", "[R] roccomp, examples 1 and 2", {
  x <- roccomp(stata_data("ct"), status, mod1, mod2)
  stata("areas", c("0.8828", "0.9302"), x$table$area)
  stata("std. err.", c("0.0317", "0.0256"), x$table$se)
  stata("chi2, p", c("2.31", "0.1282"), c(x$stats$chi2, x$stats$p))
  y <- roccomp(stata_data("ct2"), status, mod1, mod2, mod3)
  stata("three areas chi2, p", c("6.54", "0.0381"), c(y$stats$chi2, y$stats$p))
  c1 <- roccomp(stata_data("ct2"), status, mod1, mod2, mod3,
                contrast = c(1, 0, -1))
  stata("contrast chi2, p", c("5.25", "0.0220"), c(c1$stats$chi2, c1$stats$p))
})

block("stci-1", "stci", "[ST] stci, single-failure data", {
  d <- stset(stata_data("page2"), time, failure = dead)
  x <- stci(d, by = group)$table
  stata("median", c("216", "233", "232"), x$estimate)
  stata("median SE", c("7.661029", "3.081611", "2.562933"), x$se)
  stata("median CI", c("190", "234", "232", "280", "213", "239"),
        c(rbind(x$lower, x$upper)))
  p <- stci(d, by = group, p = 25)$table
  stata("p25", c("190", "232", "198"), p$estimate)
  stata("p25 SE", c("13.43601", "19.42378", "10.76878"), p$se)
  r <- stci(d, by = group, rmean = TRUE)$table
  stata("rmean", c("218.7566", "241.8571", "231.3522"), r$estimate)
  stata("rmean SE", c("9.122424", "11.34728", "7.700819"), r$se)
  e <- stci(d, emean = TRUE)$table
  stata("emean", "234.2557", e$estimate)
})

block("stcrreg-1", "stcrreg", "[ST] stcrreg, example 1", {
  s <- stset(stata_data("hypoxia"), dftime, failure = failtype,
             failure_values = 1)
  x <- stcrreg(s, ifp, tumsize, pelnode, compete = failtype == 2)
  stata("log pseudolikelihood", "-138.5308", x$stats$ll)
  stata("SHR", c("1.033206", "1.297332", ".4588123"), x$table$estimate)
  stata("robust SE", c(".0178938", ".1271191", ".1972067"), x$table$se)
  stata("Wald chi2", "33.21", x$stats$chi2)
  same_as("counts", c(33, 17, 59),
          c(x$stats$failures, x$stats$competing, x$stats$censored))
})

block("margins-contrast-1", "margins", "[R] logit postestimation, margins r.smoke, contrast", {
  d <- stata_data("lbw")
  fit <- logit(d, low ~ age + factor(race) + factor(smoke) + ptl + factor(ht) +
                 factor(ui))
  x <- margins(fit, smoke, contrast = TRUE)
  stata("chi2, p", c("6.32", "0.0119"), c(x$tests$chi2, x$tests$p))
  stata("contrast", c(".1832779", ".0728814", ".0404329", ".3261229"),
        unlist(x$table[c("estimate", "se", "lower", "upper")]))
  y <- margins(fit, smoke, contrast = TRUE, at = list(age = 25))
  stata("at age 25", c("6.19", "0.0129", ".1808089", ".0726777"),
        c(y$tests$chi2, y$tests$p, y$table$estimate, y$table$se))
})

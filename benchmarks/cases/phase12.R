# Zero-truncated Poisson, against Stata's [R] tpoisson example 1.

block("tpoisson-runshoes-1", "tpoisson", "[R] tpoisson, example 1", {
  d <- stata_data("runshoes")
  fit <- tpoisson(d, shoes ~ rpweek + mpweek + male + age + married)
  stata("log likelihood", "-86.257994", fit$stats$ll)
  stata("LR chi-squared", "22.75", fit$stats$chi2)
  stata("model degrees of freedom", "5", fit$stats$df_model)
  stata("model p-value", ".0004", fit$stats$p)
  stata("coefficients", c(".1575811", ".0210673", ".0446134",
                           ".0185565", "-.1283912"),
        fit$table$estimate[match(c("rpweek", "mpweek", "male", "age",
                                   "married"),
                                 fit$table$term)])
  against("intercept coefficient, Stata manual reference", -1.205844,
          fit$table$estimate[fit$table$term == "(Intercept)"])
  stata("standard errors", c(".1097893", ".0091113", ".2444626",
                              ".0137786", ".2785044"),
        fit$table$se[match(c("rpweek", "mpweek", "male", "age",
                             "married"), fit$table$term)])
  against("intercept standard error, Stata manual reference", .6619774,
          fit$table$se[fit$table$term == "(Intercept)"])
})

block("tnbreg-medpar-1", "tnbreg", "[R] tnbreg, example 1", {
  d <- stata_data("medpar")
  fit <- tnbreg(d, los ~ died + hmo + type2 + type3, cluster = provnum)
  stata("log pseudolikelihood", "-4737.535", fit$stats$ll)
  stata("Wald chi-squared", "36.01", fit$stats$chi2)
  stata("model p-value", ".0000", fit$stats$p)
  same_as("cluster count", "54", fit$stats$clusters, kind = "package")
  names <- c("died", "hmo", "type2", "type3", "(Intercept)")
  estimates <- fit$table$estimate[match(names, fit$table$term)]
  stata("coefficients", c("-.0754173", ".2685095", ".7668101",
                           "2.224028"), estimates[-1L])
  against("died coefficient, Stata manual reference", -.2521884,
          estimates[1L])
  standard_errors <- fit$table$se[match(names, fit$table$term)]
  stata("robust standard errors", c(".061533", ".0533132", ".0666474",
                                    ".034727"), standard_errors[c(1:3, 5)])
  against("type3 robust standard error, Stata manual reference", .2183505,
          standard_errors[4L])
  stata("log dispersion parameter", "-.630108",
        fit$table$estimate[fit$table$term == "/lnalpha"])
  stata("dispersion parameter", ".5325343", fit$stats$alpha)
})

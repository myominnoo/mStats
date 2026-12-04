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

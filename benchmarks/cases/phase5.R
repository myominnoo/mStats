# Regression and post-estimation: printed output from Stata's reference manual.

term <- function(fit, name,
                 columns = c("estimate", "se", "lower", "upper")) {
  row <- fit$table[fit$table$term == name, ]
  if (nrow(row) != 1L) stop("no single term ", name)
  unlist(row[columns])
}
model_stats <- function(fit, names) unlist(fit$stats[names])

block("regress-1", "regress", "[R] regress, examples 1-3", {
  d <- stata_data("auto")
  x <- regress(d, mpg, weight, foreign)
  stata("anova SS", c("1619.2877", "824.171761", "2443.45946"), x$anova$ss)
  stata("fit", c("74", "69.75", "0.6627", "0.6532", "3.4071"),
        model_stats(x, c("n", "f", "r2", "r2_adjusted", "root_mse")))
  stata("weight", c("-.0065879", ".0006371", "-.0078583", "-.0053175"),
        term(x, "weight"))
  stata("foreign", c("-1.650029", "1.075994", "-3.7955", ".4954422"),
        term(x, "foreign"))
  stata("cons", c("41.6797", "2.165547", "37.36172", "45.99768"),
        term(x, "(Intercept)"))
  d$gp100m <- 100 / d$mpg
  x <- regress(d, gp100m ~ weight + foreign, beta = TRUE)
  stata("beta", c(".9870255", ".2236673"), x$table$beta[2:3])
  x <- regress(d, weight, length, noconstant = TRUE)
  stata("noconstant", c("3450.13", "0.9793", "0.9790", "451.68"),
        model_stats(x, c("f", "r2", "r2_adjusted", "root_mse")))
  stata("noconstant slope", c("16.29829", ".2774752", "15.74528", "16.8513"),
        term(x, "length"))
  d$gpmw <- ((1 / d$mpg) / d$weight) * 100 * 1000
  x <- regress(d, gpmw, foreign, vce = "robust")
  stata("robust F", c("13.13", "0.0005", "0.2180", ".21605"),
        model_stats(x, c("f", "p", "r2", "root_mse")))
})

block("logistic-1", "logistic", "[R] logistic, example 1", {
  d <- stata_data("lbw")
  x <- logistic(d, low ~ age + lwt + factor(race) + smoke + ptl + ht + ui)
  stata("model", c("189", "33.22", "0.0001", "-100.724", "0.1416"),
        model_stats(x, c("n", "chi2", "p", "ll", "r2_pseudo")))
  stata("age", c(".9732636", ".0354759", ".9061578", "1.045339"),
        term(x, "age"))
  stata("lwt", c(".9849634", ".0068217", ".9716834", ".9984249"),
        term(x, "lwt"))
  stata("race 2", c("3.534767", "1.860737", "1.259736", "9.918406"),
        term(x, "factor(race)2"))
  stata("race 3", c("2.368079", "1.039949", "1.001356", "5.600207"),
        term(x, "factor(race)3"))
  stata("smoke", c("2.517698", "1.00916", "1.147676", "5.523162"),
        term(x, "smoke"))
  stata("ht", c("6.249602", "4.322408", "1.611152", "24.24199"),
        term(x, "ht"))
  stata("ui", c("2.1351", ".9808153", ".8677528", "5.2534"), term(x, "ui"))
  stata("cons", c("1.586014", "1.910496", ".1496092", "16.8134"),
        term(x, "(Intercept)"))
  d$age4 <- d$age / 4
  y <- logit(d, low ~ age4 + lwt + factor(race) + smoke + ptl + ht + ui)
  stata("logit age4", c("-.1084012", ".1458017", "-.3941673", ".1773649"),
        term(y, "age4"))
  stata("logit cons", c(".4612239", "1.20459", "-1.899729", "2.822176"),
        term(y, "(Intercept)"))
})

block("poisson-1", "poisson_reg", "[R] poisson, examples 1-2", {
  d <- stata_data("airline")
  x <- poisson_reg(d, injuries, XYZowned, exposure = n, irr = TRUE)
  stata("model", c("9", "1.77", "0.1836", "-23.027177", "0.0370"),
        model_stats(x, c("n", "chi2", "p", "ll", "r2_pseudo")))
  stata("IRR", c("1.463467", ".406872", ".8486578", "2.523675"),
        term(x, "XYZowned"))
  stata("cons", c("58.04416", "8.558145", "43.47662", "77.49281"),
        term(x, "(Intercept)"))
  d <- stata_data("dollhill3")
  x <- poisson_reg(d, deaths ~ smokes + factor(agecat), exposure = pyears,
                   irr = TRUE)
  stata("Doll model", c("922.93", "-33.600153", "0.9321"),
        model_stats(x, c("chi2", "ll", "r2_pseudo")))
  stata("smokes", c("1.425519", ".1530638", "1.154984", "1.759421"),
        term(x, "smokes"))
  stata("age 5", c("40.45121", "7.775511", "27.75326", "58.95885"),
        term(x, "factor(agecat)5"))
})

block("nbreg-1", "nbreg", "[R] nbreg, example 1", {
  d <- stata_data("rod93")
  # the manual's `generate` stores logexp in single precision
  d$logexp <- single(log(d$exposure))
  p <- poisson_reg(d, deaths ~ factor(cohort), offset = logexp)
  stata("poisson", c("49.16", "-2159.5159", "0.0113"),
        model_stats(p, c("chi2", "ll", "r2_pseudo")))
  stata("goodness of fit", c("4190.689", "15387.67"), p$gof$chi2)
  x <- nbreg(d, deaths ~ factor(cohort), offset = logexp)
  stata("model", c("0.40", "0.8171", "-131.3799", "0.0015"),
        model_stats(x, c("chi2", "p", "ll", "r2_pseudo")))
  stata("cohort 2", c("-.2676187", ".7237203", "-1.686084", "1.150847"),
        term(x, "factor(cohort)2"))
  stata("cons", c("-2.086731", ".511856", "-3.08995", "-1.083511"),
        term(x, "(Intercept)"))
  stata("lnalpha", c(".5939963", ".2583615", ".0876171", "1.100376"),
        term(x, "/lnalpha"))
  stata("alpha", c("1.811212", ".4679475", "1.09157", "3.005295"),
        term(x, "alpha"))
  stata("LR alpha", "4056.27", x$stats$chi2_alpha)
})

block("ologit-1", "ologit", "[R] ologit, examples 1-2", {
  d <- stata_data("fullauto")
  x <- ologit(d, rep77, foreign)
  stata("model", c("66", "7.97", "0.0047", "-85.908161", "0.0444"),
        model_stats(x, c("n", "chi2", "p", "ll", "r2_pseudo")))
  stata("foreign", c("1.455878", ".5308951", ".4153425", "2.496413"),
        term(x, "foreign"))
  stata("cut1", c("-2.765562", ".5988208", "-3.939229", "-1.591895"),
        term(x, "/cut1"))
  stata("cut4", c("3.123351", ".5423257", "2.060412", "4.18629"),
        term(x, "/cut4"))
  x <- ologit(d, rep77, foreign, length, mpg)
  stata("model 2", c("23.29", "-78.250719", "0.1295"),
        model_stats(x, c("chi2", "ll", "r2_pseudo")))
  stata("foreign 2", c("2.896807", ".7906411", "1.347179", "4.446435"),
        term(x, "foreign"))
  stata("length", c(".0828275", ".02272", ".0382972", ".1273579"),
        term(x, "length"))
  stata("cut4 2", c("24.69213", "5.890754", "13.14647", "36.2378"),
        term(x, "/cut4"))
})

block("mlogit-1", "mlogit", "[R] mlogit, examples 1-3", {
  d <- stata_data("sysdsn1")
  x <- mlogit(d, insure, nonwhite)
  stata("model", c("616", "9.62", "0.0081", "-551.78348", "0.0086"),
        model_stats(x, c("n", "chi2", "p", "ll", "r2_pseudo")))
  stata("prepaid", c(".6608212", ".2157321", ".2379942", "1.083648"),
        term(x, "2:nonwhite"))
  stata("uninsure", c("-1.941934", ".1782185", "-2.291236", "-1.592632"),
        term(x, "3:(Intercept)"))
  x <- mlogit(d, insure, nonwhite, base = 2, rrr = TRUE)
  stata("rrr", c(".516427", ".1114099", ".3383588", ".7882073"),
        term(x, "1:nonwhite"))
  stata("rrr 3", c(".7536233", ".2997387", ".3456255", "1.643247"),
        term(x, "3:nonwhite"))
})

block("clogit-1", "clogit_reg", "[R] clogit, example 1", {
  d <- stata_data("clogitid")
  x <- clogit_reg(d, y, x1, x2, group = id)
  stata("model", c("369", "9.07", "0.0107", "-123.41386", "0.0355"),
        model_stats(x, c("n", "chi2", "p", "ll", "r2_pseudo")))
  stata("x1", c(".653363", ".2875215", ".0898312", "1.216895"),
        term(x, "x1"))
  stata("x2", c(".0659169", ".0449555", "-.0221943", ".1540281"),
        term(x, "x2"))
})

block("glm-1", "glm_reg", "[R] glm, examples 1-3", {
  d <- stata_data("lbw")
  x <- glm_reg(d, low ~ age + lwt + factor(race) + smoke + ptl + ht + ui,
               family = "binomial")
  stata("fit", c("189", "180", "201.4479911", "182.0233425", "1.1611",
                 "-100.7239956", "-742.0665"),
        model_stats(x, c("n", "df_deviance", "deviance", "pearson", "aic",
                         "ll", "bic")))
  stata("age", c("-.0271003", ".0364504", "-.0985418", ".0443412"),
        term(x, "age"))
  d <- stata_data("ldose")
  x <- glm_reg(d, r, ldose, family = "binomial", trials = n)
  stata("logit dose", c("34.27034", "2.912141", "28.56265", "39.97803"),
        term(x, "ldose"))
  stata("logit fit", c("11.23220702", "10.0267936", "5.178781",
                       "-18.71512262", "-1.244442"),
        model_stats(x, c("deviance", "pearson", "aic", "ll", "bic")))
  x <- glm_reg(d, r, ldose, family = "binomial", trials = n,
               link = "cloglog")
  stata("cloglog dose", c("22.04118", "1.793089", "18.52679", "25.55557"),
        term(x, "ldose"))
  stata("cloglog cons", c("-39.57232", "3.229047", "-45.90114", "-33.24351"),
        term(x, "(Intercept)"))
  stata("cloglog fit", c("3.446418004", "3.294675153", "-14.82222811"),
        model_stats(x, c("deviance", "pearson", "ll")))
})

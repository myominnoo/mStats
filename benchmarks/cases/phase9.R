# 4.3.0: declared survival-time summaries, against Stata's [ST] manual.

block("stsummary-1", "stdescribe/stsum/stir/stptime", "[ST] stdescribe, stsum, stir", {
  s <- stset(stata_data("page2"), time, failure = dead)
  d <- stdescribe(s)$table
  stata("stdescribe", c("40", "40", "9118", "36"),
        d$total[match(c("Number of subjects", "Number of records", "Time at risk", "Failures"), d$category)])
  x <- stsum(s)$table
  stata("stsum", c("9118", ".0039482", "40", "198", "232", "261"),
        unlist(x[1, c("risk", "incidence_rate", "subjects", "p25", "p50", "p75")]))
  g <- stsum(s, by = group)$table
  stata("stsum by", c("4095", ".0041514", "19", "190", "216", "234",
                         "5023", ".0037826", "21", "232", "233", "280"),
        unlist(lapply(seq_len(2), function(i) g[i, c("risk", "incidence_rate", "subjects", "p25", "p50", "p75")])))
  i <- stir(s, group)
  stata("stir rates", c(".0037826", ".0041514", ".0039482"),
        c(i$table$rate[2], i$table$rate[1], sum(i$table$failures) / sum(i$table$person_time)))
  p <- stptime(s)$table
  stata("stptime", c("9118", "36", ".0039482"), c(p$person_time, p$failures, p$rate))
})

block("table-1", "table_stat", "[R] table, layout examples", {
  d <- stata_data("auto")
  lo <- table_stat(d, rep78, var = mpg, statistic = "min")$table
  hi <- table_stat(d, rep78, var = mpg, statistic = "max")$table
  stata("min mpg", c("18", "14", "12", "14", "17", "12"), lo$min)
  stata("max mpg", c("24", "24", "29", "30", "41", "41"), hi$max)
  m <- table_stat(d, rep78, var = mpg, statistic = "mean")$table
  stata("mean mpg", c("21", "19.125", "19.43333", "21.66667", "27.36364", "21.28986"),
        m$mean)
  p <- table_stat(d, rep78, var = price, statistic = "mean")$table
  stata("mean price", c("4564.5", "5967.625", "6429.233", "6071.5", "5913", "6146.043"),
        p$mean)
})

# Follow-up checks for power helpers and lrtest, against Stata manual output.

block("power-twomeans-1", "power_twomeans",
      "[PSS-2] power twomeans, example 1", {
  x <- power_twomeans(0, 1, power = 0.8)
  stata("total sample size", "34", x$table$n)
  stata("sample size per group", "17", x$table$n1)
})

block("power-twoproportions-1", "power_twoproportions",
      "[PSS-2] power twoproportions, example 1", {
  x <- power_twoproportions(0.015, 0.001, power = 0.8)
  stata("total sample size", "1270", x$table$n)
  stata("sample size per group", "635", x$table$n1)
})

block("power-cox-1", "power_cox", "[PSS-2] power cox, example 1", {
  x <- power_cox(0.5, power = 0.8)
  stata("required events", "66", x$table$events)
})

block("lrtest-1", "lrtest", "[R] lrtest, example 1", {
  d <- stata_data("lbw")
  full <- logistic(d, low, age, lwt, factor(race), smoke, ptl, ht, ui)
  restricted <- logistic(d, low, factor(race), smoke, ui)
  x <- lrtest(full, restricted)
  stata("LR chi2", "14.42", x$table$chi2)
  stata("p-value", "0.0061", x$table$p)
  stata("degrees of freedom", "4", x$table$df)
})

block("symmetry-1", "symmetry", "[R] symmetry, example 1", {
  tab <- matrix(c(47, 56, 38, 28, 61, 31, 26, 47, 10), nrow = 3,
                byrow = TRUE,
                dimnames = list(c("Agree", "Disagree", "Unsure"),
                                c("Agree", "Disagree", "Unsure")))
  cells <- as.data.frame(as.table(tab), stringsAsFactors = FALSE)
  d <- cells[rep(seq_len(nrow(cells)), cells$Freq), 1:2]
  names(d) <- c("before", "after")
  x <- symmetry(d, before, after)
  stata("symmetry chi2", "14.87", x$table$chi2[1])
  stata("symmetry df", "3", x$table$df[1])
  stata("Stuart-Maxwell chi2", "14.78", x$table$chi2[2])
  stata("Stuart-Maxwell df", "2", x$table$df[2])
})

block("proportion-1", "proportion", "[R] proportion, examples 1-2", {
  d <- stata_data("auto2")
  overall <- proportion(d, rep78)$table
  category <- c("Poor", "Fair", "Average", "Good", "Excellent")
  overall <- overall[match(category, overall$category), ]
  stata("overall proportion", c(".0289855", ".115942", ".4347826",
                                 ".2608696", ".1594203"),
        overall$proportion)
  stata("overall standard error", c(".0201966", ".0385422", ".0596787",
                                      ".0528625", ".0440694"), overall$se)
  stata("overall lower CI", c(".0070794", ".058317", ".3214848",
                               ".1695907", ".0895793"), overall$lower)
  stata("overall upper CI", c(".1110924", ".2173648", ".5553295",
                               ".3788629", ".267702"), overall$upper)

  grouped <- proportion(d, rep78, by = foreign)$table
  domestic <- grouped[grouped$over == "foreign = Domestic", ]
  domestic <- domestic[match(category, domestic$category), ]
  stata("domestic proportion", c(".0416667", ".1666667", ".5625",
                                  ".1875", ".0416667"),
        domestic$proportion)
  stata("domestic standard error", c(".0288424", ".0537914", ".0716027",
                                       ".0563367", ".0288424"),
        domestic$se)
  stata("domestic lower CI", c(".0101825", ".084534", ".4184154",
                                ".0993684", ".0101825"), domestic$lower)
  stata("domestic upper CI", c(".1552326", ".3022522", ".6967587",
                                ".3255432", ".1552326"), domestic$upper)
})

block("total-analytic-1", "total", "base R analytic total formula", {
  d <- stata_data("auto2")
  x <- total(d, price)$table
  values <- d$price[!is.na(d$price)]
  against("unweighted total", sum(values), x$total)
  against("analytic standard error", sqrt(length(values)) * sd(values),
          x$se)
  critical <- qt(.975, length(values) - 1)
  against("t-based confidence limits",
          sum(values) + c(-1, 1) * critical *
            sqrt(length(values)) * sd(values),
          c(x$lower, x$upper))
})

block("ratio-1", "ratio", "[R] ratio, example 1", {
  d <- stata_data("fuel")
  x <- ratio(d, mpg1, mpg2)$table
  stata("ratio estimate", ".9230769", x$ratio)
  stata("linearized standard error", ".032493", x$se)
  stata("lower confidence limit", ".8515603", x$lower)
  stata("upper confidence limit", ".9945936", x$upper)
})

block("expandcl-1", "expandcl", "[D] expandcl, example 1", {
  d <- data.frame(
    cl = rep(c(10, 20, 30, 40, 50, 60), each = 2),
    x = 1:12, n = rep(c(-1, 0, 1, 2.7, 3, NA), each = 2)
  )
  x <- expandcl(d, n, cl, generate = "newcl")
  stata("observations created", "8", nrow(x) - nrow(d))
  stata("resulting cluster copies", "10", length(unique(x$newcl)))
})

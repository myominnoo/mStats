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

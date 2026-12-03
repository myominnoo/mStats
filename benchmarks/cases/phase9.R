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

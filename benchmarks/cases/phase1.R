# Exploring data: printed output from Stata's data and reference manuals.

block("describe-1", "describe", "[D] describe, states data", {
  x <- describe(stata_data("states"))
  same_as("size", c(50, 5), c(x$n, x$k))
  same_as("names", c("state", "region", "median_age", "marriage_rate",
                     "divorce_rate"), x$variables$name)
  same_as("label of region", "Census Region", x$variables$label[2])
})

block("codebook-1", "codebook", "[D] codebook, examples 1 and 2", {
  x <- codebook(stata_data("educ3"), fips, division)
  v <- x$variables
  stata("fips range and units", c("10060", "560050", "1"),
        c(v$min[1], v$max[1], v$units[1]))
  stata("fips unique and missing", c("956", "0"),
        c(v$unique[1], v$missing[1]))
  stata("fips mean and sd", c("256495", "156998"), c(v$mean[1], v$sd[1]))
  stata("fips percentiles", c("61462", "120426", "252848", "391360",
                              "482530"),
        unlist(v[1, c("p10", "p25", "p50", "p75", "p90")]))
  stata("division counts", c("69", "97", "202", "78", "115", "46", "89", "59",
                             "195"), x$values$freq[1:9])
  x <- codebook(stata_data("citytemp"), cooldd, heatdd)
  stata("cooling days", c("1240.41", "937.668", "411", "615", "940", "1566",
                          "2761"),
        unlist(x$variables[1, c("mean", "sd", "p10", "p25", "p50", "p75",
                                "p90")]))
  stata("heating days", c("4425.53", "2199.6"),
        unlist(x$variables[2, c("mean", "sd")]))
})

block("summ-1", "summ", "[R] summarize, examples 1 and 2", {
  d <- stata_data("auto2")
  x <- summ(d, price, mpg, rep78)$table
  stata("obs", c("74", "74", "69"), x$obs)
  stata("mean", c("6165.257", "21.2973", "3.405797"), x$mean)
  stata("sd", c("2949.496", "5.785503", ".9899323"), x$sd)
  stata("range", c("3291", "15906"), c(x$min[1], x$max[1]))
  y <- summ(d, mpg, detail = TRUE)$table
  stata("percentiles", c("12", "14", "14", "18", "20", "25", "29", "34",
                         "41"),
        unlist(y[c("p1", "p5", "p10", "p25", "p50", "p75", "p90", "p95",
                   "p99")]))
  stata("moments", c("33.47205", ".9487176", "3.975005"),
        unlist(y[c("variance", "skewness", "kurtosis")]))
  z <- summ(dplyr::group_by(d, foreign), mpg, detail = TRUE)$table
  stata("by group", c("16.5", "19", "22.49887", ".7712432", "3.441459"),
        unlist(z[1, c("p25", "p50", "variance", "skewness", "kurtosis")]))
})

block("inspect-1", "inspect", "[D] inspect, examples", {
  x <- inspect(stata_data("auto"), mpg)$table
  stata("counts", c("74", "0", "21"),
        c(x$positive, x$missing, x$unique))
})

block("count-1", "count_obs", "[D] count, examples", {
  d <- stata_data("countxmpl")
  stata("all", "641", count_obs(d)$table$n)
  stata("condition", "0", count_obs(d, income < 0)$table$n)
  stata("sex", "1", count_obs(d, sex == 3)$table$n)
})

block("tab-1", "tab", "[R] tabulate oneway and twoway", {
  x <- tab(stata_data("hiway"), spdlimit)$table
  stata("freq", c("1", "3", "7", "15", "11", "1", "1"), x$freq)
  stata("percent", c("2.56", "7.69", "17.95", "38.46", "28.21", "2.56",
                     "2.56"), x$percent)
  stata("cumulative", c("2.56", "10.26", "28.21", "66.67", "94.87", "97.44",
                        "100.00"), x$cumulative)
  y <- tab(dplyr::group_by(stata_data("hiway2"), rate), spdcat, row = TRUE)$table
  stata("cells", c("3", "5", "3", "19", "6", "1", "2", "0", "0"), y$freq)
  stata("row percent", c("27.27", "45.45", "27.27", "73.08"),
        y$row_percent[1:4])
  z <- tab(dplyr::group_by(stata_data("citytemp2"), agecat), region, chi2 = TRUE)
  stata("chi2", "61.2877", z$stats$chi2)
  a <- tab(dplyr::group_by(stata_data("dose"), `function`), dose, chi2 = TRUE,
           lrchi2 = TRUE, V = TRUE, exact = TRUE)
  stata("tests", c("6.7780", "0.148", "6.9844", "0.137", "0.1879", "0.145"),
        unlist(a$stats[c("chi2", "p", "lrchi2", "p_lr", "cramers_v",
                         "p_exact")]))
})

block("tabstat-1", "tabstat", "[R] tabstat, examples", {
  d <- stata_data("auto")
  x <- tabstat(dplyr::group_by(d, foreign), price, weight, mpg, rep78,
               statistics = c("mean", "sd", "min", "max"))
  numbers <- as.data.frame(x)
  value <- function(variable, statistic) {
    numbers$value[numbers$variable == variable &
                    numbers$statistic == statistic]
  }
  stata("price means", c("6072.423", "6384.682", "6165.257"),
        value("price", "mean"))
  stata("mpg sd", c("4.743297", "6.611187"), value("mpg", "sd")[1:2])
  stata("rep78 means", c("3.020833", "4.285714", "3.405797"),
        value("rep78", "mean"))
})

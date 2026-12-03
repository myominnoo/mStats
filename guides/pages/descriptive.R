# Walk-through of the commands in UCLA OARC's Stata learning module
# "Descriptive information and statistics". Only the commands and the numbers
# needed for comparison are recorded here, in our own words otherwise; the
# page itself is not copied.

page <- list(
  title = "Describing data: Stata and mStats side by side",
  source_name = paste("UCLA OARC, Stata Learning Modules:",
                      "Descriptive information and statistics"),
  source_url = paste0("https://stats.oarc.ucla.edu/stata/modules/",
                      "descriptive-information-and-statistics/"),
  data = "auto",
  data_note = paste(
    "The page uses an older copy of Stata's auto data: it calls three",
    "variables hdroom, displ and gratio (now headroom, displacement and",
    "gear_ratio) and its rows are in a different order. The comparisons here",
    "use the current file from Stata Press."))

# value(item, what the page prints, R expression that gives mStats' value)
value <- function(item, page, mstats) {
  list(item = item, page = page, mstats = substitute(mstats))
}

step <- function(id, title, stata, r, explain, values = list(), gap = NULL,
                 notes = character()) {
  list(id = id, title = title, stata = stata, r = r, explain = explain,
       values = values, gap = gap, notes = notes)
}

cars <- c("Dodge Magnum", "Datsun 510", "Ford Mustang", "Linc. Versailles",
          "Plym. Sapporo", "Plym. Arrow", "Cad. Eldorado", "AMC Spirit",
          "Pont. Catalina", "Chev. Nova")

steps <- list(
  step("load", "Load the data", "sysuse auto",
    'library(mStats)\nauto <- haven::read_dta("auto.dta")',
    "R keeps data in a named object, so each command takes it as its first argument.",
    list(value("observations", "74", nrow(auto)),
         value("variables", "12", ncol(auto)))),

  step("describe", "Overview of the file", "describe",
    "x <- describe(auto)\nx",
    "Lists the size of the data and each variable.",
    list(value("observations", "74", x$n),
         value("variables", "12", x$k)),
    notes = c(
      "Storage types read as double: haven converts Stata's byte, int and float.",
      "The value-label column shows how many labels there are, not the label's name.")),

  step("codebook", "Codebook",
    "codebook",
    "x <- codebook(auto, price, mpg, rep78, headroom, foreign)\nx",
    "Shown for five variables to keep this short; codebook(auto) covers all.",
    list(
      value("price: range", c("3291", "15906"),
            unlist(x$variables[1, c("min", "max")])),
      value("price: unique, missing", c("74", "0"),
            unlist(x$variables[1, c("unique", "missing")])),
      value("price: mean, sd", c("6165.26", "2949.5"),
            unlist(x$variables[1, c("mean", "sd")])),
      value("price: percentiles", c("3895", "4195", "5006.5", "6342",
                                    "11385"),
            unlist(x$variables[1, c("p10", "p25", "p50", "p75", "p90")])),
      value("mpg: mean, sd", c("21.2973", "5.7855"),
            unlist(x$variables[2, c("mean", "sd")])),
      value("rep78: unique, missing", c("5", "5"),
            unlist(x$variables[3, c("unique", "missing")])),
      value("rep78: frequencies", c("2", "8", "30", "18", "11"),
            x$values$freq[x$values$name == "rep78" &
                            x$values$value %in% 1:5]),
      value("headroom: frequencies", c("4", "13", "14", "13", "15", "10",
                                       "4", "1"),
            x$values$freq[x$values$name == "headroom"]))),

  step("inspect", "Quick check of values", "inspect",
    "x <- inspect(auto, price, mpg, rep78, headroom, foreign)\nx",
    "Counts negative, zero, positive, whole and missing values.",
    list(
      value("price: unique", "74", x$table$unique[1]),
      value("mpg: unique", "21", x$table$unique[2]),
      value("rep78: total, missing, unique", c("69", "5", "5"),
            unlist(x$table[3, c("total", "missing", "unique")])),
      value("headroom: integers, non-integers", c("37", "37"),
            unlist(x$table[4, c("integer", "noninteger")])),
      value("foreign: zero, positive", c("52", "22"),
            unlist(x$table[5, c("zero", "positive")])))),

  step("list", "List observations",
    "list make price mpg rep78 foreign in 1/10",
    paste0("list_obs(auto, make, price, mpg, rep78, foreign, rows = 1:10)\n\n",
           "# the ten cars the page shows, found by name\n",
           # three names to a line, never breaking inside a name
           "cars <- c(", paste(vapply(split(paste0('"', cars, '"'),
                                            (seq_along(cars) - 1L) %/% 3L),
                                      paste, "", collapse = ", "),
                               collapse = ",\n          "),
           ")\n",
           "shown <- match(cars, auto$make)\n",
           "x <- list_obs(auto, make, price, mpg, rep78, foreign,\n",
           "              rows = shown, nolabel = TRUE)\nx"),
    "in 1/10 becomes rows = 1:10. The page's file is sorted differently, so its ten cars are looked up by name.",
    list(
      value("price of the ten cars",
            c("5886", "5079", "4187", "13466", "6486", "4647", "14500",
              "3799", "5798", "3955"), auto$price[shown]),
      value("mpg of the ten cars",
            c("16", "24", "21", "14", "26", "28", "14", "22", "18", "19"),
            auto$mpg[shown]),
      value("rep78 where recorded", c("2", "4", "3", "3", "3", "2", "4", "3"),
            stats::na.omit(auto$rep78[shown])))),

  step("tabulate", "One-way tables", "tabulate rep78\ntabulate foreign",
    "x <- tab(auto, rep78)\nx\ny <- tab(auto, foreign, nolabel = TRUE)\ny",
    "tabulate is tab(). The page's file has no value labels, so nolabel = TRUE shows 0 and 1.",
    list(
      value("rep78: frequencies", c("2", "8", "30", "18", "11"),
            x$table$freq),
      value("rep78: percent", c("2.90", "11.59", "43.48", "26.09", "15.94"),
            x$table$percent),
      value("rep78: cumulative", c("2.90", "14.49", "57.97", "84.06",
                                   "100.00"), x$table$cumulative),
      value("foreign: frequencies", c("52", "22"), y$table$freq),
      value("foreign: percent", c("70.27", "29.73"), y$table$percent))),

  step("tab1", "Several one-way tables", "tab1 rep78 foreign",
    "tab(auto, rep78, foreign, nolabel = TRUE)",
    "Given several variables, tab() makes one table for each, as tab1 does."),

  step("plot", "Table with a bar plot", "tabulate rep78, plot",
    'x <- tab(auto, rep78)\ncat(paste0(x$table$value, " | ", strrep("*", x$table$freq)), sep = "\\n")',
    "The counts are in x$table, so one line draws the bars.",
    list(value("bar lengths", c("2", "8", "30", "18", "11"), x$table$freq)),
    gap = "tab() has no plot option."),

  step("twoway", "Two-way table", "tabulate rep78 foreign",
    "x <- auto |>\n  dplyr::group_by(foreign) |>\n  tab(rep78, nolabel = TRUE)\nx",
    "Group by the column variable, then tabulate the row variable.",
    list(value("counts, row by row",
               c("2", "0", "8", "0", "27", "3", "9", "9", "2", "9"),
               x$table$freq))),

  step("column", "Column percentages",
    "tabulate rep78 foreign, column\ntabulate rep78 foreign, column nofreq",
    "by_origin <- dplyr::group_by(auto, foreign)\nx <- tab(by_origin, rep78, nolabel = TRUE, col = TRUE)\nx\ntab(by_origin, rep78, nolabel = TRUE, col = TRUE, nofreq = TRUE)",
    "Stata's column option is col = TRUE; nofreq = TRUE keeps only percentages. Argument order does not matter.",
    list(value("column percentages, row by row",
               c("4.17", "0.00", "16.67", "0.00", "56.25", "14.29", "18.75",
                 "42.86", "4.17", "42.86"), x$table$col_percent))),

  step("summarize", "Summary statistics", "summarize mpg",
    "x <- summ(auto, mpg)\nx",
    "summarize is summ(), because summarise() already belongs to dplyr.",
    list(value("obs, mean, sd, min, max",
               c("74", "21.2973", "5.785503", "12", "41"),
               unlist(x$table[1, c("obs", "mean", "sd", "min", "max")])))),

  step("detail", "Detailed summary", "summarize mpg, detail",
    "x <- summ(auto, mpg, detail = TRUE)\nx",
    "Adds percentiles, extreme values, variance, skewness and kurtosis.",
    list(
      value("percentiles 1 to 99",
            c("12", "14", "14", "18", "20", "25", "29", "34", "41"),
            unlist(x$table[1, paste0("p", c(1, 5, 10, 25, 50, 75, 90, 95,
                                            99))])),
      value("four smallest", c("12", "12", "14", "14"),
            unlist(x$table[1, paste0("smallest", 1:4)])),
      value("four largest", c("34", "35", "35", "41"),
            unlist(x$table[1, paste0("largest", 4:1)])),
      value("variance, skewness, kurtosis",
            c("33.47205", ".9487176", "3.975005"),
            unlist(x$table[1, c("variance", "skewness", "kurtosis")])))),

  step("by", "Summaries by group",
    "sort foreign\nby foreign: summarize mpg",
    "x <- auto |>\n  dplyr::group_by(foreign) |>\n  summ(mpg)\nx",
    "by foreign: becomes dplyr::group_by(). No sorting is needed.",
    list(
      value("domestic: obs, mean, sd, min, max",
            c("52", "19.82692", "4.743297", "12", "34"),
            unlist(x$table[1, c("obs", "mean", "sd", "min", "max")])),
      value("foreign: obs, mean, sd, min, max",
            c("22", "24.77273", "6.611187", "14", "41"),
            unlist(x$table[2, c("obs", "mean", "sd", "min", "max")])))),

  step("tabsum", "Table of summaries",
    "tabulate foreign, summarize(mpg)\ntabulate rep78, summarize(price)",
    paste0('x <- tabstat(dplyr::group_by(auto, foreign), mpg, statistics = c("mean", "sd", "n"))\nx\n',
           'y <- tabstat(dplyr::group_by(auto, rep78), price, statistics = c("mean", "sd", "n"))\ny'),
    "tabstat() with by gives the same mean, standard deviation and count.",
    list(
      value("mpg means: domestic, foreign, total",
            c("19.826923", "24.772727", "21.297297"),
            x$table$value[x$table$statistic == "mean"]),
      value("mpg standard deviations",
            c("4.7432972", "6.6111869", "5.7855032"),
            x$table$value[x$table$statistic == "sd"]),
      value("price means by rep78, then total",
            c("4564.5", "5967.625", "6429.2333", "6071.5", "5913",
              "6146.0435"),
            y$table$value[y$table$statistic == "mean"]),
      value("price standard deviations",
            c("522.55191", "3579.3568", "3525.1398", "1709.6083",
              "2615.7628", "2912.4403"),
            y$table$value[y$table$statistic == "sd"])),
    gap = "tab() has no summarize() option; tabstat() gives the same numbers in a different layout."))

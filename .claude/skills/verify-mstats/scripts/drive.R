# User journeys against the installed package. Each journey prints the command
# and its output, then checks facts against base R rather than against mStats.
library(mStats)
options(width = 80)

journey <- function(title, expr) {
  cat("\n## ", title, "\n> ", paste(deparse(substitute(expr)), collapse = " "),
      "\n", sep = "")
  result <- expr
  print(result)
  invisible(result)
}

x <- journey("describe-all", describe(airquality))
stopifnot(x$n == nrow(airquality), x$k == ncol(airquality),
          identical(x$variables$name, names(airquality)),
          identical(x$variables$type,
                    ifelse(vapply(airquality, is.integer, TRUE),
                           "int", "double") |> unname()))

x <- journey("describe-varlist", describe(iris, Species, Sepal.Length))
stopifnot(identical(x$variables$name, c("Species", "Sepal.Length")),
          x$variables$value_labels[1] == nlevels(iris$Species))

journey("describe-short", describe(mtcars, short = TRUE))
journey("describe-simple", describe(mtcars, simple = TRUE))
journey("describe-numbers", describe(CO2, numbers = TRUE))

cohort <- data.frame(patient_identifier_code = c("A01", "B002"),
                     sex = c(1, 2))
attr(cohort, "label") <- "Pilot cohort"
attr(cohort$sex, "label") <- "Sex recorded at enrolment"
attr(cohort$sex, "labels") <- c(male = 1, female = 2)
x <- journey("describe-labels", describe(cohort))
stopifnot(x$variables$type[1] == "str4", x$variables$value_labels[2] == 2)
journey("describe-fullnames", describe(cohort, fullnames = TRUE))

x <- journey("codebook-detail", codebook(airquality, Ozone, Month))
ozone <- airquality$Ozone[!is.na(airquality$Ozone)]
stopifnot(x$variables$obs[1] == length(ozone),
          x$variables$missing[1] == sum(is.na(airquality$Ozone)),
          all.equal(x$variables$mean[1], mean(ozone)),
          all.equal(x$variables$p50[1], median(ozone)),
          identical(x$values$freq, as.vector(table(airquality$Month))))

journey("codebook-labels", codebook(cohort, header = TRUE))
x <- journey("codebook-compact", codebook(iris, compact = TRUE))
stopifnot(identical(x$variables$unique,
                    unname(vapply(iris, function(v) length(unique(v)), 1L))))
journey("codebook-select", codebook(mtcars, starts_with("d"), compact = TRUE))
visits <- data.frame(site = c(" north", "south east", "south east"),
                     day = as.Date("2026-03-01") + 0:2, flag = 1)
journey("codebook-types", codebook(visits))
journey("codebook-problems", codebook(visits, problems = TRUE))

grouped <- dplyr::group_by(mtcars, am)
x <- journey("codebook-groups", codebook(grouped, mpg, compact = TRUE))
stopifnot(all.equal(x$variables$mean,
                    as.vector(tapply(mtcars$mpg, mtcars$am, mean))))

# phase 1 ----------------------------------------------------------------------

x <- journey("summ", summ(airquality, Ozone, Wind))
stopifnot(all.equal(x$table$mean, c(mean(airquality$Ozone, na.rm = TRUE),
                                    mean(airquality$Wind))))
journey("summ-detail", summ(mtcars, mpg, detail = TRUE))
journey("inspect", inspect(airquality, Ozone))
x <- journey("count", count_obs(airquality, Ozone > 50))
stopifnot(x$table$n == sum(airquality$Ozone > 50, na.rm = TRUE))
journey("list", list_obs(mtcars, mpg, cyl, wt, rows = 1:7, mean = TRUE))
x <- journey("tab-oneway", tab(mtcars, cyl))
stopifnot(identical(x$table$freq, as.vector(table(mtcars$cyl))))
x <- journey("tab-twoway", tab(mtcars, am, gear, row = TRUE, chi2 = TRUE,
                               exact = TRUE))
reference <- suppressWarnings(chisq.test(table(mtcars$am, mtcars$gear),
                                         correct = FALSE))
stopifnot(all.equal(x$stats$chi2, unname(reference$statistic)),
          all.equal(x$stats$p, reference$p.value))
journey("tabstat", tabstat(mtcars, mpg, wt, hp,
                           statistics = c("n", "mean", "sd", "median"),
                           by = am))

# phase 2 ----------------------------------------------------------------------

small <- data.frame(id = 1:4, site = c("b", "a", "b", "a"),
                    v1 = c(1, 2, NA, 4), v2 = c(5, NA, 7, 8))
x <- journey("egen", egen(small, total = rowtotal(v1, v2),
                          top = max(v2), by = site))
stopifnot(identical(x$total, c(6, 2, 7, 12)), identical(x$top, c(7, 8, 7, 8)))
journey("recode", recode_vars(small, v1, rules = c("1/2 = 0 'low'",
                              "3/max = 1 'high'"), generate = "level"))
yesno <- label_define(no = 0, yes = 1)
journey("label", codebook(label_values(mtcars, am, labels = yesno), am))
x <- journey("encode-decode",
             decode(encode(small, site, generate = "code"), code,
                    generate = "again"))
stopifnot(identical(x$again, small$site))
journey("duplicates", duplicates(mtcars, cyl, gear))
x <- journey("merge", merge_data(small, data.frame(site = c("a", "c"),
             town = c("north", "south")), by = site, type = "m:1"))
stopifnot(nrow(x) == 5)
journey("append", append_data(small[1:2, ], small[3:4, c("id", "v1")],
                              generate = "source"))
x <- journey("collapse", collapse_data(mtcars, mpg = mean(mpg),
             n = count(mpg), med = median(wt), by = cyl))
stopifnot(all.equal(x$mpg, as.vector(tapply(mtcars$mpg, mtcars$cyl, mean))),
          all.equal(x$med, as.vector(tapply(mtcars$wt, mtcars$cyl, median))))
long <- journey("reshape-long", reshape_long(small, "v", i = id, j = "wave"))
x <- journey("reshape-wide", reshape_wide(long, "v", i = id, j = wave))
stopifnot(identical(x$v1, small$v1), identical(x$v2, small$v2))

cat("\nAll journeys completed\n")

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

cat("\nAll journeys completed\n")

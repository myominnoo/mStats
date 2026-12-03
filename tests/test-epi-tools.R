library(mStats)
source("harness/helpers.R")

test("lrtest matches anova for glm and orders models by size", {
  big <- glm_reg(mtcars, am ~ wt + hp, family = "binomial")
  small <- glm_reg(mtcars, am ~ wt, family = "binomial")
  x <- lrtest(small, big)
  ref <- anova(glm(am ~ wt, binomial, mtcars), glm(am ~ wt + hp, binomial, mtcars),
               test = "Chisq")
  stopifnot(near(x$table$chi2, ref$Deviance[2]), x$table$df == 1,
            near(x$table$p, ref$`Pr(>Chi)`[2]),
            near(lrtest(big, small)$table$chi2, x$table$chi2))
  stopifnot(any(grepl("Assumption: small nested within big", capture.output(print(x)))))
})

test("lrtest agrees with anova for linear models and rejects bad input", {
  a <- regress(mtcars, mpg ~ wt)
  b <- regress(mtcars, mpg ~ wt + hp)
  chi2 <- 2 * (logLik(lm(mpg ~ wt + hp, mtcars)) - logLik(lm(mpg ~ wt, mtcars)))
  stopifnot(near(lrtest(a, b)$table$chi2, as.numeric(chi2)))
  expect_error_like(lrtest(a, a), "same number of parameters")
  expect_error_like(lrtest(a, regress(mtcars[1:20, ], mpg ~ wt + hp)),
                    "different")
  expect_error_like(lrtest(a, 1), "mStats model")
})

test("epi_curve counts onsets per interval and fills empty ones", {
  d <- data.frame(onset = as.Date(c("2024-01-01", "2024-01-01", "2024-01-04",
                                    NA)),
                  g = c("a", "b", "a", "a"))
  x <- epi_curve(d, onset)
  stopifnot(identical(x$table$cases, c(2L, 0L, 0L, 1L)),
            identical(x$table$cumulative, c(2L, 2L, 2L, 3L)),
            x$n_missing == 1L)
  w <- epi_curve(d, onset, "week")
  stopifnot(identical(w$table$cases, 3L))
  by <- epi_curve(dplyr::group_by(d, g), onset)
  stopifnot(nrow(by$table) == 8L, sum(by$table$cases) == 3L)
  expect_error_like(epi_curve(data.frame(x = 1:3), x), "date")
})

test("estat_brant matches the brant package", {
  d <- MASS::birthwt
  d$o <- as.integer(cut(d$bwt, c(0, 2500, 3000, 3500, 9999)))
  x <- estat_brant(ologit(d, o ~ lwt + age + smoke))$table
  stopifnot(x$variable[1] == "All", nrow(x) == 4L, all(x$df[-1] == 2))
  if (requireNamespace("brant", quietly = TRUE)) {
    m <- MASS::polr(factor(o, ordered = TRUE) ~ lwt + age + smoke, d, Hess = TRUE)
    ref <- brant::brant(m)
    stopifnot(max(abs(x$chi2[-1] - ref[-1, "X2"])) < 1e-3)
  }
  expect_error_like(estat_brant(regress(mtcars, mpg ~ wt)), "ologit")
})

test("power_twomeans and power_twoproportions agree with base R", {
  a <- power_twomeans(0, 10, sd = 15, power = 0.8)$table
  stopifnot(a$n1 == ceiling(power.t.test(delta = 10, sd = 15, power = 0.8)$n))
  b <- power_twomeans(0, 10, sd = 15, n = 60)$table
  # base R drops the opposite tail; mStats keeps it, as Stata does
  stopifnot(abs(b$power - power.t.test(n = 30, delta = 10, sd = 15)$power) < 1e-4)
  p <- power_twoproportions(0.25, 0.15, power = 0.8)$table
  stopifnot(p$n1 == ceiling(power.prop.test(p1 = 0.25, p2 = 0.15, power = 0.8)$n))
  q <- power_twoproportions(0.25, 0.15, n = 500)$table
  stopifnot(abs(q$power - power.prop.test(n = 250, p1 = 0.25, p2 = 0.15)$power) < 1e-5)
  r <- power_twoproportions(0.25, 0.15, power = 0.8, ratio = 2)$table
  stopifnot(r$n2 == 2 * r$n1, r$power >= 0.8)
  expect_error_like(power_twomeans(0, 1), "exactly one")
  expect_error_like(power_twomeans(1, 1, power = 0.8), "differ")
})

test("power_cox follows Schoenfeld's formula", {
  x <- power_cox(0.5, power = 0.8)$table
  stopifnot(x$events == ceiling((qnorm(0.975) + qnorm(0.8))^2 /
                                  (0.25 * log(0.5)^2)),
            x$power >= 0.8)
  y <- power_cox(0.5, power = 0.8, prob_event = 0.4)$table
  stopifnot(y$n == ceiling(x$events / 0.4))
  z <- power_cox(0.5, events = 66)$table
  stopifnot(near(z$power, x$power))
})

test("no vignette attaches epiDisplay, which masks mStats commands", {
  files <- list.files("../vignettes", pattern = "[.]Rmd$", full.names = TRUE,
                      recursive = TRUE)
  if (length(files)) {
    text <- unlist(lapply(files, readLines, warn = FALSE))
    stopifnot(!any(grepl("^[[:space:]]*(library|require)[(]epiDisplay[)]", text)))
  }
})

test("the Learn page lists every vignette", {
  rmd <- list.files("../vignettes", pattern = "[.]Rmd$")
  if (length(rmd) && file.exists("../vignettes/articles/learn.Rmd")) {
    learn <- paste(readLines("../vignettes/articles/learn.Rmd", warn = FALSE),
                   collapse = "\n")
    names <- sub("[.]Rmd$", "", rmd)
    stopifnot(all(vapply(names, function(n) grepl(paste0("(", n, ".html)"), learn,
                                                  fixed = TRUE), logical(1))))
  }
})

test("every vignette has a review status that the Learn page repeats", {
  rmd <- list.files("../vignettes", pattern = "[.]Rmd$", full.names = TRUE)
  learn_file <- "../vignettes/articles/learn.Rmd"
  if (length(rmd) && file.exists(learn_file)) {
    learn <- readLines(learn_file, warn = FALSE)
    for (f in rmd) {
      body <- readLines(f, warn = FALSE)
      line <- grep("review-(ai|human)-", body, value = TRUE)
      stopifnot(length(line) == 1L)
      ai <- if (grepl("review-ai-done", line)) "review-ai-done" else "review-ai-todo"
      human <- if (grepl("review-human-done", line)) "review-human-done" else "review-human-todo"
      slug <- sub("[.]Rmd$", "", basename(f))
      row <- grep(paste0("(", slug, ".html)"), learn, fixed = TRUE, value = TRUE)
      stopifnot(length(row) == 1L, grepl(ai, row, fixed = TRUE), grepl(human, row, fixed = TRUE))
    }
  }
})

finish()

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

test("symmetry matches Stata's Bowker and Stuart-Maxwell tests", {
  tab <- matrix(c(47, 56, 38, 28, 61, 31, 26, 47, 10), nrow = 3,
                byrow = TRUE,
                dimnames = list(c("Agree", "Disagree", "Unsure"),
                                c("Agree", "Disagree", "Unsure")))
  pairs <- as.data.frame(as.table(tab), stringsAsFactors = FALSE)
  d <- pairs[rep(seq_len(nrow(pairs)), pairs$Freq), 1:2]
  names(d) <- c("before", "after")
  fit <- symmetry(d, before, after)
  x <- report_table(fit)
  bowker <- (56 - 28)^2 / 84 + (38 - 26)^2 / 64 + (31 - 47)^2 / 78
  d_marginal <- c(40, -44)
  v_marginal <- matrix(c(148, -84, -84, 162), nrow = 2)
  stuart_maxwell <- drop(t(d_marginal) %*% solve(v_marginal) %*% d_marginal)
  stopifnot(near(x$chi2[1], bowker), x$df[1] == 3L,
            near(x$chi2[2], stuart_maxwell), x$df[2] == 2L,
            near(as.numeric(fit$contingency), as.numeric(tab)),
            has(shown(fit), "Stuart-Maxwell"))
  fits(fit)
})

test("symmetry drops incomplete pairs and handles factor order", {
  d <- data.frame(before = factor(c("low", "high", NA),
                                  levels = c("low", "high")),
                  after = factor(c("high", "low", "low"),
                                 levels = c("low", "high")))
  fit <- symmetry(d, before, after)
  stopifnot(identical(rownames(fit$contingency), c("low", "high")),
            report_stats(fit)$pairs == 2L,
            report_stats(fit)$excluded == 1L)
  expect_error_like(symmetry(data.frame(x = c("a", "a"), y = c("a", "a")),
                             x, y), "two observed categories")
})

test("proportion matches Stata's logit interval and category ordering", {
  d <- data.frame(rating = factor(c("fair", "good", "good", NA),
                                  levels = c("poor", "fair", "good")))
  fit <- proportion(d, rating)
  x <- report_table(fit)
  p <- 1 / 3
  se <- sqrt(p * (1 - p) / 3)
  critical <- qt(.975, 2)
  expected <- plogis(qlogis(p) + c(-1, 1) * critical * se / (p * (1 - p)))
  stopifnot(identical(x$category, c("fair", "good")),
            identical(x$obs, c(3L, 3L)),
            near(x$proportion, c(1 / 3, 2 / 3)),
            near(x$se, rep(se, 2)), near(x$lower[1], expected[1]),
            near(x$upper[1], expected[2]))
  fits(fit)
  exact <- report_table(proportion(d, rating, citype = "exact"))
  stopifnot(near(c(exact$lower[1], exact$upper[1]),
                 binom.test(1, 3)$conf.int))
})

test("proportion supports groups, missing categories, and alternative CIs", {
  d <- data.frame(rating = c(1, 2, 1, NA), group = c("a", "a", "b", "b"))
  fit <- proportion(d, rating, by = group, missing = TRUE, citype = "exact")
  x <- report_table(fit)
  stopifnot(nrow(x) == 6L, sum(x$category == "(Missing)") == 2L,
            all(x$obs == 2L), x$proportion[x$over == "group = a" &
              x$category == "1"] == 0.5,
            x$lower[x$over == "group = b" & x$category == "2"] == 0,
            !is.na(x$upper[x$over == "group = a" &
              x$category == "(Missing)"]))
  expect_error_like(proportion(data.frame(x = c(1.2, 2.4)), x),
                    "categorical variable")
})

test("proportion uses the full estimation sample degrees of freedom", {
  d <- data.frame(rating = factor(c(rep("yes", 2), rep("no", 46),
                                    rep("yes", 3), rep("no", 18))),
                  group = c(rep("a", 48), rep("b", 21)))
  fit <- proportion(d, rating, by = group)
  row <- subset(report_table(fit), over == "group = a" & category == "yes")
  p <- 2 / 48
  se <- sqrt(p * (1 - p) / 48)
  expected <- plogis(qlogis(p) + qt(.975, 68) * se / (p * (1 - p)))
  stopifnot(near(row$upper, expected))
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

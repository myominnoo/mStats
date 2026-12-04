# regress: linear regression, modelled on Stata.

regress <- function(data, ..., vce = "default", cluster = NULL, weight = NULL,
                    noconstant = FALSE, beta = FALSE, level = 95,
                    weight_type = c("frequency", "analytic")) {
  check_flags(list(noconstant = noconstant, beta = beta))
  z_value(level)
  weight_type <- match.arg(weight_type)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  cluster <- column_argument(data, rlang::enquo(cluster), "cluster")
  type <- vce_type(vce, cluster)
  extra <- list()
  extra$weight <- if (weight_type == "frequency") {
    weight_argument(data, rlang::enquo(weight))
  } else {
    value <- analytic_weight_argument(data, rlang::enquo(weight))
    if (is.null(value)) {
      stop("'weight' is required when weight_type = 'analytic'", call. = FALSE)
    }
    value
  }
  extra$cluster <- cluster
  m <- drop_collinear(model_data(data, formula, extra, !noconstant))
  if (!is.numeric(m$y) && !is.logical(m$y)) {
    stop("the outcome must be numeric", call. = FALSE)
  }
  y <- as.numeric(m$y)
  x <- m$x
  w <- m$w
  if (weight_type == "analytic") {
    w <- w * length(w) / sum(w)
    m$w <- w
    m$extra$weight <- w
  }
  n <- if (weight_type == "frequency") sum(w) else length(w)
  k <- ncol(x)
  constant <- "(Intercept)" %in% colnames(x)
  if (n <= k) stop("not enough observations", call. = FALSE)
  fit <- stats::lm.fit(x * sqrt(w), y * sqrt(w), tol = 1e-12)
  b <- fit$coefficients
  names(b) <- colnames(x)
  residual <- y - drop(x %*% b)
  rss <- sum(w * residual^2)
  centre <- if (constant) sum(w * y) / n else 0
  tss <- sum(w * (y - centre)^2)
  mss <- tss - rss
  if (!constant) mss <- sum(w * drop(x %*% b)^2)
  bread <- if (k) chol2inv(qr.R(fit$qr)) else matrix(0, 0, 0)
  dimnames(bread) <- list(colnames(x), colnames(x))
  df_residual <- n - k
  df_model <- k - constant
  sigma2 <- rss / df_residual
  slopes <- which(colnames(x) != "(Intercept)")
  clusters <- NULL
  test_df <- df_residual
  if (type == "default") {
    v <- sigma2 * bread
    f <- (mss / df_model) / sigma2
  } else {
    robust <- sandwich_vcov(bread, x * residual, w, m$extra$cluster,
                            small = k, weight_type = weight_type)
    v <- robust$vcov
    clusters <- robust$clusters
    if (!is.null(clusters)) test_df <- clusters - 1
    test <- wald_chi2(b, v, slopes)
    f <- test$chi2 / test$df
  }
  if (!df_model) f <- NA_real_
  r2 <- 1 - rss / (if (constant) tss else sum(w * y^2))
  stats <- list(
    n = n, clusters = clusters, f = f, df_model = df_model,
    df_residual = test_df,
    p = stats::pf(f, df_model, test_df, lower.tail = FALSE), r2 = r2,
    r2_adjusted = if (type == "default") {
      1 - (1 - r2) * (n - constant) / df_residual
    },
    root_mse = sqrt(sigma2), rss = rss, mss = mss,
    ll = -n / 2 * (log(2 * pi * rss / n) + 1))
  table <- coefficient_table(b, v, test_df, level, omitted = m$omitted)
  if (beta) {
    spread <- function(z) sqrt(sum(w * (z - sum(w * z) / n)^2) / (n - 1))
    table$beta <- NA_real_
    for (j in slopes) {
      table$beta[j] <- b[j] * spread(x[, j]) / spread(y)
    }
    table$lower <- table$upper <- NA_real_
  }
  anova <- if (type == "default") {
    total_df <- n - constant
    total <- if (constant) tss else sum(w * y^2)
    data.frame(source = c("Model", "Residual", "Total"),
               ss = c(total - rss, rss, total),
               df = c(df_model, df_residual, total_df),
               ms = c((total - rss) / df_model, sigma2, total / total_df))
  }
  notes <- c(if (type == "robust") "Robust standard errors",
             if (type == "cluster") "Standard errors adjusted for clusters",
             if (beta) paste("Beta:", paste(table$term[slopes],
                             format_values(table$beta[slopes]),
                             collapse = ", ")))
  new_fit("regress", "Linear regression", m,
          list(coefficients = b, vcov = v), table, stats, test_df, level,
          anova = anova, notes = notes, sigma = sqrt(sigma2), bread = bread)
}

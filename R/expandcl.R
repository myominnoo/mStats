# Duplicate complete clusters, modelled on Stata's `expandcl`.

expandcl <- function(data, times, cluster, generate = "cluster_copy") {
  check_data(data)
  if (!is.character(generate) || length(generate) != 1L || is.na(generate) ||
      !nzchar(generate)) {
    stop("`generate` must be one nonempty column name", call. = FALSE)
  }
  cluster_at <- unname(tidyselect::eval_select(rlang::enquo(cluster), data))
  if (!length(cluster_at)) stop("`cluster` must select at least one column",
                                 call. = FALSE)
  check_new_names(generate, names(data), 1L)

  copies <- rlang::eval_tidy(rlang::enquo(times), data)
  if (!is.numeric(copies) || is.complex(copies) ||
      !length(copies) %in% c(1L, nrow(data))) {
    stop("`times` must be one number or one number per row", call. = FALSE)
  }
  if (length(copies) == 1L && nrow(data) != 1L) {
    copies <- rep(copies, nrow(data))
  }
  if (any(!is.finite(copies) & !is.na(copies))) {
    stop("`times` cannot contain infinite values", call. = FALSE)
  }

  id <- group_id(lapply(cluster_at, function(i) data[[i]]))
  clusters <- unique(id)
  cluster_copies <- integer(length(clusters))
  for (g in seq_along(clusters)) {
    values <- copies[id == clusters[g]]
    if (length(values) > 1L && any(!(values == values[1] |
                                    (is.na(values) & is.na(values[1]))))) {
      stop("`times` must be constant within each cluster", call. = FALSE)
    }
    value <- values[1]
    cluster_copies[g] <- if (is.na(value) || value < 1) 1L else {
      rounded <- floor(value + 0.5)
      if (rounded > .Machine$integer.max) {
        stop("`times` is too large to expand", call. = FALSE)
      }
      as.integer(rounded)
    }
  }
  expanded_n <- sum(lengths(lapply(clusters, function(g) which(id == g))) *
                    cluster_copies)
  if (!is.finite(expanded_n) || expanded_n > .Machine$integer.max) {
    stop("expanded data would exceed the maximum supported row count",
         call. = FALSE)
  }

  indices <- integer()
  new_cluster <- integer()
  next_id <- 0L
  for (g in seq_along(clusters)) {
    members <- which(id == clusters[g])
    copies_g <- cluster_copies[g]
    indices <- c(indices, rep(members, copies_g))
    new_cluster <- c(new_cluster,
                     rep(seq.int(next_id + 1L, next_id + copies_g),
                         each = length(members)))
    next_id <- next_id + copies_g
  }
  result <- take_rows(data, indices)
  result[[generate]] <- new_cluster
  result
}

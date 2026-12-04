library(mStats)
source("harness/helpers.R")

test("expandcl reproduces Stata's cluster-copy rules", {
  d <- data.frame(cl = rep(c(10, 20, 30, 40, 50, 60), each = 2),
                  x = 1:12,
                  n = rep(c(-1, 0, 1, 2.7, 3, NA), each = 2))
  x <- expandcl(d, n, cl, generate = "newcl")
  copies <- split(x, x$newcl)
  stopifnot(nrow(x) == 20L, length(copies) == 10L,
            identical(as.integer(table(x$cl)), c(2L, 2L, 2L, 6L, 6L, 2L)),
            all(vapply(copies, function(piece) length(unique(piece$cl)) == 1L,
                       logical(1))),
            all(vapply(copies, function(piece) nrow(piece) == 2L,
                       logical(1))))
  fits(x)
})

test("expandcl accepts scalar counts and validates cluster counts", {
  d <- data.frame(id = c(2, 1, 2, 1), row = 1:4, n = c(2, 1, 3, 1))
  x <- expandcl(d, 2, id)
  stopifnot(nrow(x) == 8L, length(unique(x$cluster_copy)) == 4L)
  expect_error_like(expandcl(d, n, id), "constant within each cluster")
  expect_error_like(expandcl(d, 2, id, generate = "row"), "already exists")
  expect_error_like(expandcl(d, c(1, 2), id), "one number per row")
})

finish()

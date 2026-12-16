set.seed(7)
n <- 40; p <- 60
x <- matrix(rnorm(n * p), n)
x[, 2] <- x[, 1] + 0.3 * rnorm(n)      # a few strong correlations
x[, 9] <- -x[, 5] + 0.3 * rnorm(n)
R <- cor(x)
ut <- which(upper.tri(R), arr.ind = TRUE)
r_ut <- R[ut]

nlarge <- 25
ct <- corr.thresh(x, nlarge = nlarge, block.size = 10)

test_that("corr.thresh finds the largest absolute correlations", {
  expect_equal(sort(abs(ct$rtop), decreasing = TRUE),
               sort(abs(r_ut), decreasing = TRUE)[1:nlarge], tolerance = 1e-8)
})

test_that("corr.thresh indices point to the reported correlations", {
  # rtop holds absolute values; the sign is not returned
  expect_true(all(ct$rtop >= 0))
  expect_equal(abs(R[cbind(ct$itop, ct$jtop)]), ct$rtop, tolerance = 1e-8)
})

test_that("corr.thresh result does not depend on block.size", {
  ct2 <- corr.thresh(x, nlarge = nlarge, block.size = 7)
  key <- function(o) sort(paste(pmin(o$itop, o$jtop), pmax(o$itop, o$jtop)))
  expect_equal(key(ct2), key(ct))
})

test_that("corr.thresh histogram counts every off-diagonal correlation once", {
  expect_equal(length(ct$hy), length(ct$hx))
  expect_equal(sum(ct$hy), p * (p - 1) / 2)
})

test_that("get.thresh.adj builds the adjacency of the top correlations", {
  topno <- 10
  adj <- as.matrix(get.thresh.adj(ct, topno = topno, p = p))
  expect_equal(adj, t(adj))
  expect_equal(diag(adj), rep(1, p))
  expect_equal(sum(adj[upper.tri(adj)] != 0), topno)
  expect_true(all(adj[cbind(ct$itop[1:topno], ct$jtop[1:topno])] == 1))
  adj0 <- as.matrix(get.thresh.adj(ct, topno = topno, p = p, include.diagonal = FALSE))
  expect_equal(sum(diag(adj0)), 0)
})

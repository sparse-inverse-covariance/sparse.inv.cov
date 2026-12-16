test_that("mvn.transf keeps dimensions, column means/sds and ranks", {
  set.seed(11)
  X <- cbind(rexp(300), runif(300), rnorm(300, 5, 2))
  Y <- mvn.transf(X)
  expect_equal(dim(Y), dim(X))
  sd_n <- function(z) sqrt(mean((z - mean(z))^2))
  expect_equal(colMeans(Y), colMeans(X), tolerance = 0.05)
  expect_equal(apply(Y, 2, sd_n), apply(X, 2, sd_n), tolerance = 0.1)
  # monotone transform (tails are clipped, so ties are allowed at the ends)
  for (j in seq_len(ncol(X))) {
    expect_true(all(diff(Y[order(X[, j]), j]) >= 0), info = j)
  }
})

test_that("mvn.transf output is close to normal", {
  set.seed(12)
  y <- mvn.transf(matrix(rexp(2000), ncol = 1))[, 1]
  z <- (y - mean(y)) / sd(y)
  pr <- c(0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95)
  expect_lt(max(abs(quantile(z, pr) - qnorm(pr))), 0.05)
})

test_that("dgc2dgr and dgr2dgc are inverses and preserve the matrix", {
  set.seed(13)
  m <- rsparsematrix(8, 8, density = 0.3)
  m <- as(m, "CsparseMatrix")
  r <- dgc2dgr(m)
  expect_s4_class(r, "dgRMatrix")
  expect_equal(as.matrix(r), as.matrix(m))
  back <- dgr2dgc(r)
  expect_s4_class(back, "dgCMatrix")
  expect_equal(as.matrix(back), as.matrix(m))
})

test_that("perm.constr renumbers groups in order of first appearance", {
  A <- as(as(Matrix(diag(3), sparse = TRUE), "symmetricMatrix"), "CsparseMatrix")
  expect_equal(perm.constr(A, perm = 1:3, igf = c(5, 5, 2)), c(1, 1, 2))
})

test_that("the smoking data set loads", {
  data("smoking", package = "sparse.inv.cov", envir = environment())
  expect_true(exists("smoking"))
  expect_type(smoking, "list")
})

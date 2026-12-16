Om0 <- make_omega()
Om0s <- as(as(Matrix(Om0, sparse = TRUE), "symmetricMatrix"), "CsparseMatrix")

test_that("Simulate returns nsim data sets of the right size", {
  res <- Simulate(Om0s, nsamp = 30, nsim = 3, seed = 1)
  expect_length(res$data, 3)
  for (d in res$data) expect_equal(dim(d), c(30, test_p))
})

test_that("Simulate is reproducible given the seed", {
  a <- Simulate(Om0s, nsamp = 20, seed = 42)$data[[1]]
  b <- Simulate(Om0s, nsamp = 20, seed = 42)$data[[1]]
  expect_identical(a, b)
})

test_that("simulated data have the requested covariance (in the right order)", {
  X <- Simulate(Om0s, nsamp = 50000, seed = 1)$data[[1]]
  expect_lt(max(abs(cov(X) - solve(Om0))), 0.03)
  expect_lt(max(abs(solve(cov(X)) - Om0)), 0.1)
})

test_that("Simulate adds the mean M", {
  M <- matrix(seq_len(test_p), 1000, test_p, byrow = TRUE)
  X <- Simulate(Om0s, M = M, nsamp = 1000, seed = 1)$data[[1]]
  expect_lt(max(abs(colMeans(X) - seq_len(test_p))), 0.3)
})

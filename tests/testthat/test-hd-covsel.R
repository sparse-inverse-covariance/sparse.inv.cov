Om0 <- make_omega()
A   <- incidence(Om0)
X   <- sim_data(Om0, n = 400)
S   <- mle_S(X)
fit <- quietly(hd.covsel(X, A, nsamp = nrow(X), eps = 1e-7))

test_that("hd.covsel converges", {
  expect_equal(fit$iflag, 0)
  expect_lt(fit$gnorm, 1e-5)
})

test_that("sigma.inv has exactly the zero pattern of A", {
  expect_equal(pattern(fit$sigma.inv, 1e-12), pattern(A))
})

test_that("fitted Sigma matches S on the graph (MLE optimality conditions)", {
  k <- kkt(fit$sigma.inv, S, A)
  expect_lt(k$off_pattern, 1e-12)
  expect_lt(k$on_pattern, 1e-4)
})

test_that("reported F is -(log det Omega - tr(S Omega)) at the returned estimate", {
  expect_equal(fit$F, neg_loglik(fit$sigma.inv, S), tolerance = 1e-6)
})

test_that("returned sigma equals solve(sigma.inv) on the pattern", {
  on <- pattern(A)
  Sig <- solve(as.matrix(fit$sigma.inv))
  expect_equal(as.matrix(fit$sigma)[on], Sig[on], tolerance = 1e-6)
})

test_that("estimate is close to the true precision matrix", {
  expect_lt(max(abs(as.matrix(fit$sigma.inv) - Om0)), 0.3)
})

test_that("a complete graph gives solve(S)", {
  Afull <- as(Matrix(1, test_p, test_p, sparse = TRUE), "CsparseMatrix")
  ffull <- quietly(hd.covsel(X, Afull, nsamp = nrow(X), eps = 1e-8))
  expect_equal(as.matrix(ffull$sigma.inv), solve(S), tolerance = 1e-4,
               ignore_attr = TRUE)
})

test_that("init.A = TRUE restarting from the solution returns the solution", {
  start <- as(as(fit$sigma.inv, "generalMatrix"), "CsparseMatrix")
  refit <- quietly(hd.covsel(X, start, nsamp = nrow(X), eps = 1e-7, init.A = TRUE))
  expect_equal(as.matrix(refit$sigma.inv), as.matrix(fit$sigma.inv), tolerance = 1e-4)
  expect_lte(refit$niter, fit$niter)
})

test_that("corr = TRUE fits the correlation matrix", {
  fc <- quietly(hd.covsel(X, A, nsamp = nrow(X), eps = 1e-7, corr = TRUE))
  R <- cov2cor(cov(X))
  k <- kkt(fc$sigma.inv, R, A)
  expect_lt(k$on_pattern, 1e-4)
  expect_equal(diag(solve(as.matrix(fc$sigma.inv))), rep(1, test_p), tolerance = 1e-4)
})

# Shared test models and checks.
#
# The key idea: the maximum likelihood estimate of a covariance selection model
# with a fixed zero pattern A is characterised exactly (Dempster, 1972) by
#   (1) Omega_hat[i, j] == 0 for every (i, j) not in A,
#   (2) Sigma_hat[i, j] == S[i, j] for every (i, j) in A (incl. the diagonal),
#       where Sigma_hat = solve(Omega_hat) and S = crossprod(Xc) / n.
# So we can check hd.covsel without any reference implementation.
#
# The test graph is deliberately irregular (a hub, a chain and a cycle) so that
# the fill-reducing permutation used internally is not the identity and the
# pattern is not invariant under it: any error in undoing the permutation shows.

suppressPackageStartupMessages(library(Matrix))

# Turn deprecated Matrix coercions into errors so they are caught by the tests
options(Matrix.warnDeprecatedCoerce = 2)

test_edges <- rbind(
  c(1, 2), c(1, 3), c(1, 4), c(1, 5),       # hub at node 1
  c(5, 6), c(6, 7), c(7, 8), c(8, 9),       # chain
  c(10, 11), c(11, 12), c(12, 13), c(13, 10), # 4-cycle
  c(9, 14), c(3, 15), c(14, 15)
)
test_p <- 15

# A positive definite precision matrix with the given edge pattern.
make_omega <- function(p = test_p, edges = test_edges, value = 0.3) {
  Om <- diag(p)
  Om[edges] <- value
  Om[edges[, 2:1, drop = FALSE]] <- value
  # make it diagonally dominant, so certainly positive definite
  diag(Om) <- 1 + rowSums(abs(Om - diag(diag(Om))))
  Om
}

# 0/1 incidence matrix (diagonal included) as dgCMatrix, as hd.covsel expects
incidence <- function(Om) {
  A <- (as.matrix(Om) != 0) * 1
  diag(A) <- 1
  as(Matrix(A, sparse = TRUE), "CsparseMatrix")
}

# Simulate data independently of the package (Simulate() is itself under test)
sim_data <- function(Om, n, seed = 1) {
  set.seed(seed)
  R <- chol(solve(Om))
  X <- matrix(rnorm(n * ncol(Om)), n) %*% R
  scale(X, center = TRUE, scale = FALSE)
}

mle_S <- function(X) crossprod(scale(X, center = TRUE, scale = FALSE)) / nrow(X)

pattern <- function(M, tol = 0) abs(as.matrix(M)) > tol

# Maximum violation of the two optimality conditions above
kkt <- function(Om_hat, S, A) {
  Om_hat <- as.matrix(Om_hat)
  on <- pattern(A)
  Sig <- solve(Om_hat)
  list(off_pattern = max(abs(Om_hat[!on]), 0),
       on_pattern  = max(abs(Sig[on] - S[on])))
}

# -(log det Omega - tr(S Omega)), the value hd.covsel reports as F
neg_loglik <- function(Om, S) {
  Om <- as.matrix(Om)
  -(as.numeric(determinant(Om, logarithm = TRUE)$modulus) - sum(S * Om))
}

# Run code that calls the Fortran (which prints an iteration trace to stdout)
quietly <- function(expr) {
  out <- NULL
  utils::capture.output(out <- expr)
  out
}

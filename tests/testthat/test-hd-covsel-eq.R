Om0 <- make_omega()
A   <- incidence(Om0)
X   <- sim_data(Om0, n = 400)
S   <- mle_S(X)

# igf has one entry per stored element of the symmetric (upper triangle)
# version of A, in the order of its @x slot. Map those to (row, col).
igf_index <- function(A) {
  A1 <- 1e-4 * A; diag(A1) <- 1
  sA <- as(A1, "symmetricMatrix")
  data.frame(i = sA@i + 1, j = rep(seq_len(ncol(sA)), diff(sA@p)))
}
idx <- igf_index(A)

test_that("igf_index matches the length hd.covsel.eq expects", {
  expect_equal(nrow(idx), sum(pattern(A) & upper.tri(A, diag = TRUE)))
})

test_that("with no constraints, hd.covsel.eq equals hd.covsel", {
  f0 <- quietly(hd.covsel(X, A, nsamp = nrow(X), eps = 1e-7))
  fe <- quietly(hd.covsel.eq(X, A, igf = seq_len(nrow(idx)), nsamp = nrow(X),
                             eps = 1e-7))
  expect_equal(as.matrix(fe$sigma.inv), as.matrix(f0$sigma.inv), tolerance = 1e-4)
  expect_equal(fe$F, f0$F, tolerance = 1e-6)
})

test_that("unconstrained hd.covsel.eq satisfies the MLE optimality conditions", {
  fe <- quietly(hd.covsel.eq(X, A, igf = seq_len(nrow(idx)), nsamp = nrow(X),
                             eps = 1e-7))
  k <- kkt(fe$sigma.inv, S, A)
  expect_lt(k$off_pattern, 1e-12)
  expect_lt(k$on_pattern, 1e-4)
})

test_that("type = 'inv.cov' equality constraints hold and cost likelihood", {
  # tie the hub edges (1,2), (1,3), (1,4), (1,5) together
  hub <- which(idx$i != idx$j & pmin(idx$i, idx$j) == 1)
  expect_length(hub, 4)
  igf <- seq_len(nrow(idx))
  igf[hub] <- igf[hub[1]]
  igf <- match(igf, unique(igf))          # groups numbered 1..k
  fe <- quietly(hd.covsel.eq(X, A, igf = igf, nsamp = nrow(X), eps = 1e-7))
  Om <- as.matrix(fe$sigma.inv)
  vals <- Om[cbind(idx$i[hub], idx$j[hub])]
  expect_lt(diff(range(vals)), 1e-6)
  expect_equal(pattern(Om, 1e-12), pattern(A))
  f0 <- quietly(hd.covsel(X, A, nsamp = nrow(X), eps = 1e-7))
  expect_gte(fe$F, f0$F - 1e-8)            # constrained fit cannot be better
  expect_equal(fe$F, neg_loglik(Om, S), tolerance = 1e-6)
})

test_that("types 'part.corr' and 'regn' run and keep the zero pattern", {
  for (type in c("part.corr", "regn")) {
    fe <- quietly(hd.covsel.eq(X, A, igf = seq_len(nrow(idx)), nsamp = nrow(X),
                               eps = 1e-7, type = type))
    expect_equal(fe$type, type)
    Om <- as.matrix(fe$sigma.inv)
    expect_equal(pattern(Om, 1e-12), pattern(A), info = type)
    expect_true(all(eigen(Om, only.values = TRUE)$values > 0), info = type)
  }
})

test_that("wrong-length igf gives an error message", {
  expect_match(hd.covsel.eq(X, A, igf = 1:3, nsamp = nrow(X)), "igf must be")
})

# A chain graph with strong partial correlations: easy to recover
p_ch <- 20
Om_ch <- diag(p_ch)
for (i in 1:(p_ch - 1)) Om_ch[i, i + 1] <- Om_ch[i + 1, i] <- 0.45
X_ch <- sim_data(Om_ch, n = 500, seed = 3)
true_ch <- pattern(Om_ch) & upper.tri(Om_ch)

# kmax = 10 (< p - 1): the default kmax = n/10 = 50 exceeds the number of
# predictors here, which triggers a separate bug tested at the end of this file.
nb <- get.neighbs(X_ch, kmax = 10)

test_that("get.neighbs returns the five BIC graphs", {
  expect_named(nb, c("a00", "a05", "a01", "a2p", "aff"))
  for (a in nb) expect_equal(dim(a), c(p_ch, p_ch))
})

test_that("graphs are symmetric, diagonal 1, off-diagonal values in {0, 1, 2}", {
  for (nm in names(nb)) {
    a <- as.matrix(nb[[nm]])
    expect_equal(a, t(a), info = nm)
    expect_equal(diag(a), rep(1, p_ch), info = nm)
    expect_true(all(a[upper.tri(a)] %in% c(0, 1, 2)), info = nm)
  }
})

test_that("a strong chain is recovered by the EBIC graphs", {
  for (nm in c("a05", "a01")) {
    a <- as.matrix(nb[[nm]])
    or_edges  <- a != 0 & upper.tri(a)
    and_edges <- a == 2 & upper.tri(a)
    expect_true(all(or_edges[true_ch]), info = nm)          # no missed edges
    expect_lte(sum(or_edges & !true_ch), 2)                  # few false edges
    expect_gte(mean(and_edges[true_ch]), 0.9)
  }
})

test_that("more stringent criteria give sparser graphs", {
  ne <- function(a) sum(as.matrix(a)[upper.tri(a)] != 0)
  expect_gte(ne(nb$a00), ne(nb$a05))
  expect_gte(ne(nb$a05), ne(nb$a01))
})

test_that("BIC01.only returns just a01, identical to the full call", {
  nb1 <- get.neighbs(X_ch, kmax = 10, BIC01.only = TRUE)
  expect_named(nb1, "a01")
  expect_equal(as.matrix(nb1$a01), as.matrix(nb$a01))
})

test_that("cols = subset only runs the regressions for those columns", {
  cols <- 1:5
  nbs <- get.neighbs(X_ch, kmax = 10, cols = cols, BIC01.only = TRUE)
  a <- as.matrix(nbs$a01); diag(a) <- 0
  # every edge must touch one of the processed columns
  touched <- which(a != 0, arr.ind = TRUE)
  expect_true(all(touched[, 1] %in% cols | touched[, 2] %in% cols))
})

test_that("reg.select finds the true predictors of a sparse regression", {
  set.seed(5)
  Z <- matrix(rnorm(200 * 30), 200)
  y <- 2 * Z[, 3] - 1.5 * Z[, 17] + rnorm(200)
  rs <- reg.select(Z, y, kmax = 10, ff = 0)
  expect_length(rs$selected, 5)
  expect_setequal(rs$selected[[3]], c(3, 17))   # bic01
  expect_equal(dim(rs$bics), c(10, 5))
})

test_that("kmax larger than the regression path works (default kmax = n/10)", {
  # Bug (found 2026-12-16): reg.select fills a kmax-row BIC table that starts
  # at 0. If the lars path is shorter than kmax (here 19 predictors, kmax = 50)
  # and the BICs are positive, an unused zero row wins which.min() and
  # indexing fails with "subscript out of bounds".
  expect_no_error(nbd <- get.neighbs(X_ch, BIC01.only = TRUE))
  a <- as.matrix(nbd$a01)
  expect_true(all((a != 0)[true_ch]))
})

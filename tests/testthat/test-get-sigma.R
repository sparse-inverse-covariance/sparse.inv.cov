Om0 <- make_omega()
Om0s <- as(as(Matrix(Om0, sparse = TRUE), "symmetricMatrix"), "CsparseMatrix")
Sig0 <- solve(Om0)

test_that("get.sigma returns elements of solve(sigma.inv) on the pattern", {
  res <- quietly(get.sigma(Om0s))
  expect_equal(res$iflag, 0)
  on <- pattern(Om0)
  expect_equal(as.matrix(res$sigma)[on], Sig0[on], tolerance = 1e-8)
})

test_that("get.sigma reports a non positive definite matrix", {
  bad <- Om0; diag(bad) <- -1
  bads <- as(as(Matrix(bad, sparse = TRUE), "symmetricMatrix"), "CsparseMatrix")
  expect_match(suppressWarnings(quietly(get.sigma(bads))), "not positive definite")
})

test_that("sigmahat block diagonal equals the corresponding block of solve()", {
  rows <- c(2, 7, 11)
  blk <- sigmahat(Om0s, rows = rows)
  expect_equal(as.matrix(blk), Sig0[rows, rows], tolerance = 1e-8,
               ignore_attr = TRUE)
})

test_that("sigmahat entire.rows equals the corresponding rows of solve()", {
  rows <- c(2, 7, 11)
  r <- sigmahat(Om0s, rows = rows, entire.rows = TRUE)
  expect_equal(as.matrix(r), Sig0[rows, ], tolerance = 1e-8, ignore_attr = TRUE)
})

test_that("sigmahat uses col.names", {
  nm <- paste0("v", seq_len(test_p))
  r <- sigmahat(Om0s, rows = c(3, 4), entire.rows = TRUE, col.names = nm)
  expect_equal(rownames(r), c("v3", "v4"))
  expect_equal(colnames(r), nm)
})

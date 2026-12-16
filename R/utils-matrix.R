# Internal helpers for Matrix class coercions.
#
# as(x, "dgCMatrix") and as(x, "dsCMatrix") are deprecated in Matrix >= 1.5
# for most source classes; coerce through the virtual classes instead.

# any numeric matrix (dense, triplet, symmetric, ...) -> dgCMatrix
as_dgC <- function(x) {
  as(as(as(x, "dMatrix"), "generalMatrix"), "CsparseMatrix")
}

# symmetric triplet/dense -> dsCMatrix
as_dsC <- function(x) {
  as(as(as(x, "dMatrix"), "symmetricMatrix"), "CsparseMatrix")
}

# Turn the Fortran return code of driver/drivereq into an R warning.
# 0 = converged; <0 = L-BFGS error exits; 3 = start not positive definite;
# 4 = maxit function evaluations used without converging.
covsel_check_iflag <- function(iflag, maxit) {
  msg <- switch(as.character(iflag),
    "0"  = return(invisible(iflag)),
    "-1" = "the line search failed (function or gradient may be inaccurate, or eps too small)",
    "-2" = "a diagonal element of the inverse Hessian approximation was not positive",
    "-3" = "improper input parameters (n or m not positive)",
    "3"  = "the initial value is not positive definite",
    "4"  = paste0("maxit (", maxit, ") function evaluations reached without converging; ",
                  "restart with init.A = TRUE from the returned sigma.inv"),
    paste("unexpected return code", iflag))
  warning("optimisation did not converge (iflag = ", iflag, "): ", msg, call. = FALSE)
  invisible(iflag)
}

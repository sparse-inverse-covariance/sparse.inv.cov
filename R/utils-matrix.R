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

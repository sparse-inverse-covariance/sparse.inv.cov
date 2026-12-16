\name{sparse.inv.cov-internal}
\alias{dgc2dgr}
\alias{dgr2dgc}
\alias{perm.constr}
\title{Internal sparse.inv.cov functions}
\description{
Helpers used by \code{\link{hd.covsel}}, \code{\link{hd.covsel.eq}} and
\code{\link{get.sigma}}. They are exported for use in scripts but are not
needed for routine use.
}
\usage{
dgc2dgr(a)
dgr2dgc(a)
perm.constr(A, perm, igf)
}
\arguments{
  \item{a}{a \code{dgCMatrix} (for \code{dgc2dgr}) or \code{dgRMatrix} (for
    \code{dgr2dgc}).}
  \item{A}{a sparse symmetric matrix (\code{dsCMatrix}) defining the pattern
    of the inverse covariance matrix.}
  \item{perm}{a permutation of \code{1:ncol(A)}, e.g. the fill-reducing
    permutation from \code{Matrix::Cholesky}.}
  \item{igf}{an integer grouping factor with one entry per stored element
    (\code{A@x}) of \code{A}; entries with the same value are constrained to be
    equal.}
}
\value{
\code{dgc2dgr} and \code{dgr2dgc} return the same matrix in compressed sparse
row and compressed sparse column form respectively. \code{perm.constr}
returns the grouping factor for \code{A[perm, perm]}, with the groups
renumbered \code{1, 2, ...} in order of first appearance.
}
\keyword{internal}

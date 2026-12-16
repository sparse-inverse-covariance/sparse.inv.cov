#' Effects of cigarette smoke on the human airway epithelial cell transcriptome
#'
#' Normalized (RMA) transcript measurements on 22283 probe sets for 57 subjects
#' (34 current smokers and 23 never smokers) from GEO series GSE994. The former
#' smokers in that series are not included.
#'
#' @format A list with components:
#' \describe{
#'   \item{rma}{a 57 by 22283 numeric matrix of log2 expression values, with
#'     probe set identifiers as column names}
#'   \item{y}{a character vector of class labels, \code{"smokers"} or
#'     \code{"never-smoked"}}
#' }
#' @references Spira A, Beane J, Shah V, et al. (2004). Effects of cigarette
#'   smoke on the human airway epithelial cell transcriptome. \emph{Proceedings
#'   of the National Academy of Sciences USA} 101(27), 10143--10148.
#' @source \url{https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE994}
"smoking"

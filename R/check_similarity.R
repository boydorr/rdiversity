#' Check similarity matrix
#'
#' \code{check_similarity()} is used to validate similarity matrices. It stops
#' if the matrix has a negative element or is not square. A matrix checked
#' without a partition draws a warning if it has values above 1. A matrix
#' checked with a partition takes the partition's names if it has none, and is
#' put into the partition's order if it has the same names in another.
#'
#' @param similarity two-dimensional \code{matrix} of mode \code{numeric};
#' contains pair-wise similarity between types.
#' @param partition two-dimensional \code{matrix} of mode \code{numeric}
#' with rows as types (species), columns as subcommunities, and each
#' element containing the relative abundance of types in each subcommunity
#' relative to the metacommunity as a whole. In the phylogenetic case, this
#' corresponds to the proportional abundance of historical species, which is
#' calculated from the proportional abundance of terminal taxa
#'
#' @return Returns a two-dimensions \code{matrix} of mode \code{numeric}. If
#' the similarity matrix was valid, this should be identical to that which was
#' input as an argument.
#'
#' @noRd
#'
check_similarity <- function(similarity, partition) {
  if (is.data.frame(similarity)) similarity <- as.matrix(similarity)

  if (any(similarity[!is.na(similarity)] < 0)) {
    stop("similarity matrix elements must take positive values.")
  }

  if (ncol(similarity) != nrow(similarity)) {
    stop("similarity matrix must be square.")
  }

  # similarity() checks a matrix without a partition, once, when it wraps it.
  # Values above 1 are allowed. They are reported there, and not again each
  # time the matrix is used.
  if (missing(partition) && any(similarity > 1, na.rm = TRUE)) {
    warning("similarity matrix has values above 1.")
  }

  if (!missing(partition)) {
    if (nrow(similarity) != nrow(partition)) {
      stop("similarity and partition matrices must have equal types.")
    }

    if (is.null(row.names(similarity))) {
      row.names(similarity) <- row.names(partition)
      colnames(similarity) <- row.names(partition)
    }
    matched <- match_types(row.names(similarity), row.names(partition))
    if (!is.null(matched)) similarity <- similarity[matched, matched, drop = FALSE]
  }

  similarity
}

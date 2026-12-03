#' Name the kind of diversity in a result
#'
#' \code{div_type()} is used to name the kind of diversity that a result
#' reports, in its \code{div_type} column. The kinds that this package sets
#' have the names that Diversity.jl gives them, so that a result can move
#' between the two. A kind that the caller named keeps its name.
#'
#' @param dat_id object of class \code{character}; the \code{dat_id} of the
#' object that the result comes from
#'
#' @return Returns the name, as one string.
#'
#' @noRd
#'
div_type <- function(dat_id) {
  kinds <- c(
    naive = "Unique",
    UserGenerated = "Arbitrary Z",
    phybranch = "Phylogenetic Branch",
    phylogenetic = "Phylogenetic Distance",
    taxonomic = "Taxonomy",
    genetic = "Genetic (VCF)"
  )
  if (dat_id %in% names(kinds)) unname(kinds[dat_id]) else dat_id
}

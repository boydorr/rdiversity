#' Phylogenetic pairwise tip distance matrix
#'
#' Converts any \code{phylo} object to a matrix of pairwise tip-to-tip distances.
#'
#' The distances are calculated by the \code{ape} package, which has to be
#' installed. It does not have to be attached.
#'
#' @param tree object of class \code{phylo}.
#' @param precompute_dist object of class \code{logical} or \code{numeric}.
#' When TRUE (by default) a distance matrix is generated and stored in slot
#' \code{distance}, and when numeric a distance matrix is generated until the
#' number of species exceeds the defined value. \code{phy2dist()} cannot work
#' without a distance matrix, so FALSE is an error, and so is a tree with more
#' species than a numeric value. When it is not set, a tree of more than
#' 10,000 species is an error because of its size. TRUE generates a distance
#' matrix of any size.
#'
#' @return \code{phy2dist()} returns an object of class \code{distance}
#' containing a \code{matrix} of pairwise tip-to-tip distances.
#' @export
#'
phy2dist <- function(tree, precompute_dist = TRUE) {
  n_species <- length(tree$tip.label)
  # Only a matrix that was not asked for is refused for its size
  if (missing(precompute_dist)) check_matrix_size(n_species, "phy2dist", without = FALSE)
  if (is.numeric(precompute_dist)) precompute_dist <- n_species <= precompute_dist
  if (!precompute_dist) {
    stop(
      "`precompute_dist` allows no distance matrix for the ",
      format(n_species, big.mark = ",", scientific = FALSE), " species of this tree, ",
      "and phy2dist() cannot work without one. Set `precompute_dist = TRUE` to build it."
    )
  }
  if (!ape_available()) {
    stop(
      "phy2dist() needs the `ape` package to calculate the distances between ",
      "the tips of a phylogeny. Install it with install.packages(\"ape\")."
    )
  }
  dist <- ape::cophenetic.phylo(tree)

  new("distance",
    distance = dist,
    dat_id = "phylogenetic"
  )
}


#' Check that ape is installed
#'
#' \code{ape_available()} is used to check that the \code{ape} package, which
#' calculates the distances between the tips of a phylogeny, is installed. It
#' is a function of its own so that a test can replace it.
#'
#' @return Returns TRUE if \code{ape} is installed, and FALSE if it is not.
#'
#' @noRd
#'
ape_available <- function() {
  requireNamespace("ape", quietly = TRUE)
}

#' Check the size of a distance matrix built by default
#'
#' \code{check_matrix_size()} is used to validate the number of species whose
#' distance matrix a function builds without being asked for one. A matrix
#' takes 8 bytes for each pair of species, and several matrices are held while
#' it is turned into a similarity.
#'
#' @param n_species object of class \code{numeric}; the number of species
#' @param fun object of class \code{character}; the name of the function that
#' builds the matrix
#' @param without object of class \code{logical}; whether the function can
#' work without a matrix, with \code{precompute_dist = FALSE}
#' @param limit object of class \code{numeric}; the largest number of species
#' that a matrix is built for by default
#'
#' @return Returns \code{n_species}, as it was input.
#'
#' @noRd
#'
check_matrix_size <- function(n_species, fun, without, limit = 10000) {
  if (n_species > limit) {
    ways <- "Set `precompute_dist = TRUE` to build it."
    if (without) {
      ways <- paste(
        "Set `precompute_dist = FALSE` to work without one, or",
        "`precompute_dist = TRUE` to build it."
      )
    }
    stop(
      "By default ", fun, "() builds a distance matrix for at most ",
      format(limit, big.mark = ",", scientific = FALSE), " species. A matrix for ",
      format(n_species, big.mark = ",", scientific = FALSE), " species would take ",
      format(signif(8 * n_species^2 / 1e9, 3), big.mark = ",", scientific = FALSE),
      " GB. ", ways
    )
  }

  n_species
}

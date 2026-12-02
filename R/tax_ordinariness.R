#' Ordinariness of the species of a taxonomy
#'
#' \code{tax_ordinariness()} is used by \code{metacommunity()} to calculate
#' the ordinariness of each species in each subcommunity, when
#' \code{tax2dist()} built no distance matrix.
#'
#' Two species have the similarity of the lowest taxonomic level they share.
#' That is the similarity of species that share no level, and a step up for
#' each level they do share. So the ordinariness of a species is the
#' similarity of species that share no level times the abundance of the whole
#' subcommunity, and at each level a step times the abundance of the species'
#' group. No pair of species is compared.
#'
#' @param similarity object of class \code{similarity}, holding the groups of
#' a taxonomy and no similarity matrix
#' @param type_abundance two-dimensional \code{matrix} of mode \code{numeric}
#' with rows as species, columns as subcommunities, and elements containing
#' the relative abundances of species in subcommunities
#'
#' @return Returns a two-dimensional \code{matrix} of mode \code{numeric}
#' with rows as species, columns as subcommunities, and elements containing
#' the ordinariness of species within subcommunities.
#'
#' @noRd
#'
tax_ordinariness <- function(similarity, type_abundance) {
  components <- similarity@components
  groups <- check_tax_groups(components)
  if (nrow(groups) != nrow(type_abundance)) {
    stop("similarity and partition matrices must have equal types.")
  }

  tax_similarity <- unname(components$tax_similarity)
  n_levels <- ncol(groups)
  Zp.j <- matrix(tax_similarity[n_levels + 1] * colSums(type_abundance),
    nrow = nrow(type_abundance), ncol = ncol(type_abundance), byrow = TRUE
  )
  for (level in seq_len(n_levels)) {
    step <- tax_similarity[level] - tax_similarity[level + 1]
    totals <- rowsum(type_abundance, groups[, level])
    Zp.j <- Zp.j + step * totals[as.character(groups[, level]), , drop = FALSE]
  }
  dimnames(Zp.j) <- dimnames(type_abundance)

  Zp.j
}

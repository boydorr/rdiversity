#' Generate taxonomic distance matrix
#'
#' Calculates taxonomic distances between species.
#'
#' Two species are at the distance of the lowest taxonomic level they share.
#' A taxon is its name together with the names of the levels above it, so two
#' species share a level only if they have the same name at that level and at
#' every level above it. The same name can therefore be used in two higher
#' taxa, as a species epithet is in two genera.
#'
#' Without a distance matrix, \code{metacommunity()} calculates the same
#' diversity from the abundance of each taxon. That suits a taxonomy too large
#' for a matrix. A matrix for 10,000 species takes 0.8 GB, so for more species
#' than that \code{tax2dist()} gives an error unless \code{precompute_dist} is
#' set.
#'
#' @param lookup \code{data.frame} with colnames corresponding to nested
#' taxonomic levels, e.g. c('Species', 'Genus', 'Family', 'Subclass')
#' @param tax_distance \code{vector} with the distances attributed to
#' taxonomic levels defined in \code{lookup}. The highest distance is the
#' distance attributed to species that are not the same at any recorded
#' taxonomic level. e.g. c(Species = 0, Genus = 1, Family = 2, Subclass = 3,
#' Other = 4) from Shimatani.
#' @param precompute_dist object of class \code{logical} or \code{numeric}.
#' When TRUE (by default) a distance matrix is generated and stored in slot
#' \code{distance}, when FALSE no distance matrix is generated, and when numeric
#' a distance matrix is generated until the number of species exceeds the
#' defined value. When it is not set, a taxonomy of more than 10,000 species
#' is an error because of its size. TRUE generates a distance matrix of any
#' size.
#'
#' @return \code{tax2dist()} returns an object of class \code{distance}
#' containing a \code{matrix} of pairwise taxonomic distances
#' @export
#'
#' @references Shimatani, K. 2001. On the measurement of species diversity
#' incorporating species differences. Oikos 93:135–147.
#'
#' @examples
#' # Create Lookup table
#' Species <- c("tenuifolium", "asterolepis", "simplex var.grandiflora", "simplex var.ochnacea")
#' Genus <- c("Protium", "Quararibea", "Swartzia", "Swartzia")
#' Family <- c("Burseraceae", "Bombacaceae", "Fabaceae", "Fabaceae")
#' Subclass <- c("Sapindales", "Malvales", "Fabales", "Fabales")
#' lookup <- cbind.data.frame(Species, Genus, Family, Subclass)
#'
#' # Assign values for each level (Shimatani's taxonomic distance)
#' tax_distance <- c(Species = 0, Genus = 1, Family = 2, Subclass = 3, Other = 4)
#'
#' # Generate pairwise distances
#' distance <- tax2dist(lookup, tax_distance)
#' similarity <- dist2sim(distance, "linear")
#'
tax2dist <- function(lookup,
                     tax_distance,
                     precompute_dist = TRUE) {
  tax_distance <- sort(tax_distance)
  tax_cols <- names(tax_distance)[-length(tax_distance)]
  if (length(intersect(tax_cols, colnames(lookup))) != length(tax_cols)) {
    stop("The columns in the taxonomy have to include the columns mentioned in the distance vector")
  }
  # Only a matrix that was not asked for is refused for its size
  if (missing(precompute_dist)) check_tax_size(nrow(lookup))
  lookup <- lookup[, tax_cols, drop = FALSE]
  groups <- tax_groups(lookup)

  if (is.numeric(precompute_dist)) {
    n <- apply(lookup, 2, function(x) length(unique(x)))
    S <- max(n)
    precompute_dist <- ifelse(S > precompute_dist, FALSE, TRUE)
  }

  # Calculate distance matrix

  if (precompute_dist) {
    n <- nrow(groups)
    species <- unlist(lookup[, 1])
    dist <- matrix(tax_distance[length(tax_distance)],
      nrow = n, ncol = n, dimnames = list(species, species)
    )

    # From the highest level down, which leaves each pair of species with the
    # distance of the lowest level they share. The matrix is filled a group at
    # a time, which needs no working copy of it.
    for (level in rev(seq_along(tax_cols))) {
      for (members in split(seq_len(n), groups[, level])) {
        dist[members, members] <- tax_distance[level]
      }
    }

    return(new("distance",
      distance = dist,
      dat_id = "taxonomic",
      components = list(
        precompute = TRUE,
        tax_distance = tax_distance
      )
    ))

    # Don't calculate distance matrix
  } else {
    return(new("distance",
      dat_id = "taxonomic",
      components = list(
        precompute = FALSE,
        tax_distance = tax_distance,
        tax_groups = groups
      )
    ))
  }
}


#' Check the size of a taxonomic distance matrix
#'
#' \code{check_tax_size()} is used to validate the number of species of a
#' taxonomy whose distance matrix \code{tax2dist()} builds by default. A
#' matrix takes 8 bytes for each pair of species, and several matrices are
#' held while it is turned into a similarity.
#'
#' @param n_species object of class \code{numeric}; the number of species
#'
#' @return Returns \code{n_species}, as it was input.
#'
#' @noRd
#'
check_tax_size <- function(n_species) {
  limit <- 10000
  if (n_species > limit) {
    stop(
      "By default tax2dist() builds a distance matrix for at most ",
      format(limit, big.mark = ",", scientific = FALSE), " species. A matrix for ",
      format(n_species, big.mark = ",", scientific = FALSE), " species would take ",
      format(signif(8 * n_species^2 / 1e9, 3), big.mark = ",", scientific = FALSE),
      " GB. Set `precompute_dist = FALSE` to work without one, or ",
      "`precompute_dist = TRUE` to build it."
    )
  }

  n_species
}

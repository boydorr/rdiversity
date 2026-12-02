#' Group the species of a taxonomy at each level
#'
#' \code{tax_groups()} is used to number the taxon that each species belongs
#' to at each taxonomic level. A taxon is its name together with the names of
#' the levels above it. So two species are in the same group at a level only
#' if they have the same name at that level and at every level above it.
#'
#' @param lookup \code{data.frame} or \code{matrix} with rows as species and
#' columns as taxonomic levels, lowest level first; contains the name of each
#' species at each level
#'
#' @return Returns a \code{matrix} of mode \code{integer} with rows as species
#' and columns as taxonomic levels. Each element is the number of the group
#' that the species belongs to at that level. The groups of a level are
#' numbered from 1, in the order they first appear.
#'
#' @noRd
#'
tax_groups <- function(lookup) {
  lookup <- as.matrix(lookup)
  if (anyNA(lookup)) {
    stop("The taxonomy must not contain missing values.")
  }

  groups <- matrix(NA_integer_,
    nrow = nrow(lookup), ncol = ncol(lookup),
    dimnames = list(lookup[, 1], colnames(lookup))
  )
  # From the highest level down, so that each group carries the group above it
  above <- rep(1L, nrow(lookup))
  for (level in rev(seq_len(ncol(lookup)))) {
    name <- match(lookup[, level], unique(lookup[, level]))
    key <- paste(name, above)
    above <- match(key, unique(key))
    groups[, level] <- above
  }

  groups
}


#' Check the groups of a taxonomy
#'
#' \code{check_tax_groups()} is used to fetch the groups that
#' \code{tax2dist()} keeps in place of a distance matrix. It stops if there
#' are none.
#'
#' @param components \code{list}; the components of a \code{distance} or
#' \code{similarity} object
#'
#' @return Returns the \code{matrix} of groups.
#'
#' @noRd
#'
check_tax_groups <- function(components) {
  if (is.null(components$tax_groups)) {
    stop(
      "This object holds neither a matrix nor the groups of a taxonomy. ",
      "Build it again with tax2dist()."
    )
  }

  components$tax_groups
}


#' Largest distance in a taxonomy
#'
#' \code{tax_max_d()} is used to find the largest distance between two species
#' of a taxonomy that holds no distance matrix. It is the distance of the
#' level above the highest level at which the species are in more than one
#' group. If they are all one species, it is the distance of the lowest level.
#'
#' @param components \code{list}; the components of a \code{distance} object
#' that \code{tax2dist()} returned without a distance matrix
#'
#' @return Returns the largest distance, an object of class \code{numeric}.
#'
#' @noRd
#'
tax_max_d <- function(components) {
  groups <- check_tax_groups(components)
  n_groups <- apply(groups, 2, max)

  unname(components$tax_distance[1 + max(which(n_groups > 1), 0)])
}

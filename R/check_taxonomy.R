#' Check the names of a taxonomy
#'
#' \code{check_taxonomy()} is used to validate the table of a taxonomy. Each
#' row is a species, with a name of its own at the lowest level. A name at a
#' higher level belongs to one taxon, so it is under the same name at the
#' level above wherever it appears. No name is missing.
#'
#' @param lookup \code{data.frame} or \code{matrix} with rows as species and
#' columns as taxonomic levels, lowest level first; contains the name of each
#' species at each level
#'
#' @return Returns \code{lookup}, as a \code{matrix}.
#'
#' @noRd
#'
check_taxonomy <- function(lookup) {
  lookup <- as.matrix(lookup)
  if (anyNA(lookup)) {
    stop("The taxonomy must not contain missing values.")
  }

  levels <- colnames(lookup)
  species <- lookup[, 1]
  repeated <- unique(species[duplicated(species)])
  if (length(repeated) > 0) {
    stop(
      "These names are in more than one row at the lowest level of the taxonomy, ",
      levels[1], ": ", list_names(repeated),
      ". Each row must be a species with a name of its own."
    )
  }

  for (level in seq_len(ncol(lookup) - 1)[-1]) {
    name <- lookup[, level]
    above <- lookup[, level + 1]
    # The rows whose name above is not the one above the first row of their name
    split <- unique(name[above != above[match(name, name)]])
    if (length(split) > 0) {
      stop(
        "These names at the level ", levels[level], " are under more than one name ",
        "at the level ", levels[level + 1], ": ", list_names(split),
        ". A name at a level must belong to one taxon."
      )
    }
  }

  lookup
}


#' List names in an error
#'
#' \code{list_names()} is used to write names into an error message. It gives
#' the first five, and the number of the rest.
#'
#' @param names \code{vector} of mode \code{character}; the names to list
#'
#' @return Returns one string.
#'
#' @noRd
#'
list_names <- function(names) {
  shown <- paste(utils::head(names, 5), collapse = ", ")
  if (length(names) > 5) {
    shown <- paste0(shown, ", and ", length(names) - 5, " more")
  }

  shown
}

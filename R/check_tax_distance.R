#' Check the distances of taxonomic levels
#'
#' \code{check_tax_distance()} is used to validate the distances that
#' \code{tax2dist()} attributes to the levels of a taxonomy. The levels are
#' listed from the lowest up, each once, with distances that do not decrease.
#' There is at least one. The last entry is the distance of species that share
#' no level, under a name that is not a column of the taxonomy. The order
#' given is the only way to tell which of two levels at the same distance is
#' the lower, so it is never changed.
#'
#' @param tax_distance \code{vector} of mode \code{numeric}, with names; the
#' distances to check
#' @param lookup \code{data.frame} with a column for each taxonomic level
#'
#' @return Returns \code{tax_distance}, as it was input.
#'
#' @noRd
#'
check_tax_distance <- function(tax_distance, lookup) {
  levels <- names(tax_distance)
  if (!is.numeric(tax_distance) || is.null(levels) || anyNA(tax_distance)) {
    stop("`tax_distance` must be a named vector of distances, with no missing value.")
  }
  if (length(levels) < 2) {
    stop(
      "`tax_distance` must give the distance of at least one level before that of ",
      "species that share no level."
    )
  }
  if (anyDuplicated(levels) > 0) {
    stop(
      "`tax_distance` gives these levels more than once: ",
      paste(unique(levels[duplicated(levels)]), collapse = ", "), "."
    )
  }
  if (is.unsorted(tax_distance)) {
    stop(
      "The distances in `tax_distance` must not decrease. List the levels from the ",
      "lowest up, and the distance of species that share no level last."
    )
  }

  last <- length(levels)
  known <- levels %in% colnames(lookup)
  if (known[last]) {
    stop(
      "`tax_distance` must end with the distance of species that share no level, ",
      "under a name that is not a column of `lookup`."
    )
  }
  if (!all(known[-last])) {
    stop(
      "These levels of `tax_distance` are not columns of `lookup`: ",
      paste(levels[-last][!known[-last]], collapse = ", "),
      ". Only its last entry, for species that share no level, may have such a name."
    )
  }

  tax_distance
}

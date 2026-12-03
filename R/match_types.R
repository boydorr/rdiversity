#' Match the types of a similarity to those of a partition
#'
#' \code{match_types()} is used to pair the types of a similarity with the
#' types of a partition by their names. Where the two have the same names in
#' another order, it gives the order to put the similarity into, with a
#' warning. Where their names differ, it stops. Where either has no names, the
#' types are paired by position, and there is nothing to do.
#'
#' @param similarity_types \code{vector} of mode \code{character}; the names
#' of the types of the similarity, or NULL
#' @param partition_types \code{vector} of mode \code{character}; the names
#' of the types of the partition, or NULL
#'
#' @return Returns the positions, among the types of the similarity, of the
#' types of the partition. Returns NULL where the similarity is to be left as
#' it is.
#'
#' @noRd
#'
match_types <- function(similarity_types, partition_types) {
  # Names of different lengths are not matched. Either one of the two has no
  # names, or their sizes differ, which is refused elsewhere.
  if (length(similarity_types) != length(partition_types) ||
    identical(as.character(similarity_types), as.character(partition_types))) {
    return(NULL)
  }

  absent <- setdiff(partition_types, similarity_types)
  if (length(absent) > 0) {
    stop(
      "These types of the partition are not types of the similarity: ",
      list_names(absent), ". Give the two the same names, or take the names off ",
      "one of them to pair the types by position."
    )
  }
  if (anyDuplicated(partition_types) > 0) {
    stop(
      "The types of the partition and of the similarity cannot be matched by ",
      "name: a name is used more than once, and the two are not in the same order."
    )
  }

  warning(
    "The types of the similarity are not in the order of the partition. They ",
    "have been matched by name."
  )
  match(partition_types, similarity_types)
}

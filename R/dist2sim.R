#' Distance to similarity
#'
#' Converts \code{distance} objects into \code{similarity} objects.
#'
#' Distances can be transformed either *linearly* or *exponentially*. That is
#' \code{1 - k * dist} for non-negative values, or \code{exp(-k * dist)},
#' respectively. If \code{normalise} is true, then \code{dist = dist/max_d},
#' where \code{max_d} is by default the largest distance. A \code{max_d} of
#' zero is accepted only when every distance is zero. The distances are then
#' left as they are, so that types no distance apart have a similarity of 1.
#'
#' @param dist object of class \code{distance}
#' @param transform object of class \code{character}, can be either "linear"
#' or "exponential"
#' @param k scaling parameter
#' @param normalise object of class \code{logical}, which when TRUE will
#' normalise distances to one
#' @param max_d object of class \code{numeric}; the distance that distances
#' are divided by when \code{normalise} is TRUE, by default the largest
#' distance. It can be zero only when every distance is zero
#'
#' @return \code{dist2sim(x)} returns an object of class \code{similarity}.
#' @include similarity.R class-similarity.R
#' @export
#'
dist2sim <- function(dist,
                     transform,
                     k = 1,
                     normalise = TRUE,
                     max_d) {
  if (!inherits(dist, "distance")) {
    stop("The argument `dist` must be of class `distance`.")
  }

  # If a distance matrix is available, convert it into a similarity matrix
  if (length(dist@distance) != 0) {
    similarity <- dist@distance
    if (missing(max_d)) max_d <- max(dist@distance)
    max_d <- check_max_d(max_d, dist@distance)
    # A max_d of zero is not divided by. Every distance is then zero, and
    # stays at zero, which gives a similarity of 1.
    if (normalise && !isTRUE(max_d == 0)) similarity <- similarity / max_d
    if (transform == substr("linear", 1, nchar(transform))) {
      similarity <- pmax(1 - k * similarity, 0)
      transform <- "linear"
    }
    if (transform == substr("exponential", 1, nchar(transform))) {
      similarity <- exp(-k * similarity)
      transform <- "exponential"
    }

    return(new("similarity",
      similarity = similarity,
      dat_id = dist@dat_id,
      components = dist@components,
      parameters = list(
        transform = transform,
        k = k,
        normalise = normalise,
        max_d = max_d
      )
    ))
  } else {
    # If there is no distance matrix...

    if (dist@dat_id == "taxonomic") {
      components <- dist@components

      tax_similarity <- components$tax_distance
      if (missing(max_d)) max_d <- max(tax_similarity)
      max_d <- check_max_d(max_d, tax_similarity)
      # A max_d of zero is not divided by here either
      if (normalise && !isTRUE(max_d == 0)) {
        tax_similarity <- tax_similarity / max_d
      }
      if (transform == substr("linear", 1, nchar(transform))) {
        tax_similarity <- pmax(1 - k * tax_similarity, 0)
      }
      if (transform == substr("exponential", 1, nchar(transform))) {
        tax_similarity <- exp(-k * tax_similarity)
      }

      new_components <- append(
        components,
        list(tax_similarity = tax_similarity), 3
      )

      return(new("similarity",
        dat_id = dist@dat_id,
        components = new_components,
        parameters = list(
          transform = transform,
          k = k,
          normalise = normalise,
          max_d = max_d
        )
      ))
    }
  }
}


#' Check the distance to normalise by
#'
#' \code{check_max_d()} is used to validate \code{max_d}, the distance that
#' \code{dist2sim()} normalises by. It can be zero only when every distance
#' is zero.
#'
#' @param max_d object of class \code{numeric}; the distance to normalise by
#' @param distance \code{matrix} or \code{vector} of mode \code{numeric};
#' contains the distances being converted
#'
#' @return Returns \code{max_d}, as it was input.
#'
#' @noRd
#'
check_max_d <- function(max_d, distance) {
  if (isTRUE(max_d == 0) && any(distance > 0, na.rm = TRUE)) {
    stop("`max_d` can only be zero when every distance is zero.")
  }

  max_d
}

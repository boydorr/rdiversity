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
#' @param transform object of class \code{character}, either "linear", the
#' default, or "exponential". The first letters of either name are enough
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
                     transform = "linear",
                     k = 1,
                     normalise = TRUE,
                     max_d) {
  if (!inherits(dist, "distance")) {
    stop("The argument `dist` must be of class `distance`.")
  }
  transform <- check_transform(transform)

  # If a distance matrix is available, convert it into a similarity matrix
  if (length(dist@distance) != 0) {
    similarity <- dist@distance
    if (missing(max_d)) max_d <- max(dist@distance)
    max_d <- check_max_d(max_d, dist@distance)
    # A max_d of zero is not divided by. Every distance is then zero, and
    # stays at zero, which gives a similarity of 1.
    if (normalise && !isTRUE(max_d == 0)) similarity <- similarity / max_d
    if (transform == "linear") {
      similarity <- pmax(1 - k * similarity, 0)
    }
    if (transform == "exponential") {
      similarity <- exp(-k * similarity)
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
      # There is no matrix to take the largest distance from, so it comes
      # from the groups of the species
      largest <- tax_max_d(components)
      if (missing(max_d)) max_d <- largest
      max_d <- check_max_d(max_d, largest)
      # A max_d of zero is not divided by here either
      if (normalise && !isTRUE(max_d == 0)) {
        tax_similarity <- tax_similarity / max_d
      }
      if (transform == "linear") {
        tax_similarity <- pmax(1 - k * tax_similarity, 0)
      }
      if (transform == "exponential") {
        tax_similarity <- exp(-k * tax_similarity)
      }

      new_components <- append(
        components,
        list(tax_similarity = tax_similarity), 2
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


#' Check the name of a transform
#'
#' \code{check_transform()} is used to validate \code{transform}, the name of
#' the transform that \code{dist2sim()} applies. The name is "linear" or
#' "exponential", or the first letters of one of them.
#'
#' @param transform object of class \code{character}; the name to check
#'
#' @return Returns the full name of the transform.
#'
#' @noRd
#'
check_transform <- function(transform) {
  transforms <- c("linear", "exponential")
  found <- if (length(transform) == 1) pmatch(transform, transforms) else NA
  if (is.na(found)) {
    stop("`transform` must be \"linear\" or \"exponential\".")
  }

  transforms[found]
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

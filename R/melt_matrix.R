#' Melt a matrix into long format
#'
#' \code{melt_matrix()} is used to turn a matrix into a \code{data.frame}
#' with a row for each element: columns \code{Var1} (the name of its row),
#' \code{Var2} (the name of its column) and \code{value}. The names are
#' character, as they were written. Rows or columns with no names are numbered
#' from 1.
#'
#' @param x a \code{matrix}.
#'
#' @return a \code{data.frame} with columns \code{Var1}, \code{Var2}, \code{value}.
#'
#' @noRd
#'
melt_matrix <- function(x) {
  rows <- rownames(x)
  if (is.null(rows)) rows <- seq_len(nrow(x))
  cols <- colnames(x)
  if (is.null(cols)) cols <- seq_len(ncol(x))
  data.frame(
    Var1 = rep(as.character(rows), times = ncol(x)),
    Var2 = rep(as.character(cols), each = nrow(x)),
    value = as.vector(x),
    stringsAsFactors = FALSE
  )
}

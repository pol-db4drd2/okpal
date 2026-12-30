#' Is a given color (probably) within a given gamut?
#'
#' This function can be used to avoid fallback colors from `colourspace` for OKLab points not actually within the sRGB gamut.
#'
#' @param    color `matrix` or `data.frame` with columns `l`, `a`, and `b`.
#' @param exterior `matrix` or `data.frame` with columns `l`, `a`, and `b`.
#' @return a `data.frame` with columns `l`, `a`, `b`, and `interior` (logical).
#' @export
interior <- function(color, exterior) {
  exterior <- dplyr::as_tibble(exterior)
  exterior <- dplyr::distinct(exterior)
  exterior <- dplyr::select(exterior, tidyselect::all_of(c("l", "a", "b")))
  exterior <- as.matrix(exterior)

  color <- dplyr::as_tibble(color)

  probe <- dplyr::select(color, tidyselect::all_of(c("l", "a", "b")))

  probe <- dplyr::group_by(probe)
  probe <- dplyr::mutate(probe, i = dplyr::row_number())
  probe <- dplyr::group_by(probe, .data$i)
  probe <- tidyr::nest(probe)
  probe <- dplyr::mutate(probe, data = dplyr::first(.data$data))

  probe <- dplyr::mutate(probe, interior = surrounded(dplyr::first(.data$data), t(exterior)))
  probe <- tidyr::unnest(probe, "data")

  dplyr::select(probe, -tidyselect::any_of("i"))
}

surrounded <- function(X, Y) {
  X <- as.numeric(X)

  x <- matrix(X, nrow = 3, ncol = ncol(Y))

  z <- Y - x
  z <- t(z)
  z <- sign(z)
  z <- unique(z)
  z <- abs(z)

  z <- sum(exp(rowSums(log(z))))

  z == 8
}

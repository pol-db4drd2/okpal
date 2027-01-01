scale_okray_d <- function(
    name = ggplot2::waiver(),
    ...,
    low = "#020202",
    high = "#f0d507",
    na.value = "#00000000",
    aesthetics = "fill"
) {
  ggplot2::discrete_scale(
    aesthetics,
    name = name,
    palette = pal_ray_d(high, low), # yes, apparently
    na.value = na.value,
    ...
  )
}

#' Discrete palettes ranging linearly through the OKLab space
#'
#' @inheritParams ggplot2::scale_colour_gradient
#' @inherit scale_fill_okring_c return
#' @rdname scale_okray_d
#' @export
scale_color_okray_d <- scale_fact(scale_okray_d, "color")

#' @rdname scale_okray_d
#' @export
scale_colour_okray_d <- scale_fact(scale_okray_d, "colour")

#' @rdname scale_okray_d
#' @export
scale_fill_okray_d <- scale_fact(scale_okray_d, "fill")

pal_ray_d <- function(low, high) {
  funny <- function(n) {okray(low, high, n)}

  scales::new_discrete_palette(funny, "colour")
}

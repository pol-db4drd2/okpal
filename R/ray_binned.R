scale_okray_b <- function(
    name = ggplot2::waiver(),
    ...,
    low = "#020202",
    high = "#f0d507",
    na.value = "#00000000",
    guide = "coloursteps",
    aesthetics = "fill"
) {
  hx <- okray(low, high)

  p <- scales::pal_gradient_n(hx)

  ggplot2::scale_fill_binned(
    palette = p,
    aesthetics = aesthetics,
    guide = guide,
    na.value = na.value,
    ...
  )
}

#' Binned palettes ranging linearly through the OKLab space
#'
#' These are binned versions of the continuous palettes ([scale_color_okray_c]).
#'
#' Lumpy OKLab-to-hex conversion near pure black (`"#000000"`) may be less of an issue here than in the continuous case.
#'
#' @inheritParams ggplot2::scale_fill_binned
#' @inheritParams scale_fill_okray_c
#' @inherit scale_fill_okring_b return
#' @rdname scale_okray_b
#' @export
scale_color_okray_b <- scale_fact(scale_okray_b, "color")

#' @rdname scale_okray_b
#' @export
scale_colour_okray_b <- scale_fact(scale_okray_b, "colour")

#' @rdname scale_okray_b
#' @export
scale_fill_okray_b <- scale_fact(scale_okray_b, "fill")


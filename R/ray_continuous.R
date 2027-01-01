okray <- function(low, high, n = 257) {
  dn <- colourspace::hex_to_oklab(low)
  up <- colourspace::hex_to_oklab(high)

  ok <- sapply(c("l", "a", "b"), function(x) {seq(dn[[x]], up[[x]], length.out = n)})

  colourspace::oklab_to_hex(ok)
}

scale_okray_c <- function(
    name = ggplot2::waiver(),
    ...,
    low = "#020202",
    high = "#f0d507",
    na.value = "#00000000",
    guide = "colourbar",
    aesthetics = "fill"
) {
  hx <- okray(low, high)

  ggplot2::scale_color_gradientn(
    name = name,
    colours = hx,
    na.value = na.value,
    guide = guide,
    aesthetics = aesthetics,
    ...
  )
}

#' Continuous palettes ranging linearly through the OKLab space
#'
#' These are gradient palettes, calculated in OKLab space to take advantage of its high perceptual uniformity compared to CIELAB.
#'
#' Consider avoiding pure black (`"#000000"`) due to lumpy conversion between hex and OKLab at this extreme.
#'
#' OKLab versions of `_gradient2` and `_gradientn` are not in the pipeline. Arbitrary midpoints would complicate use of OKLab for uniformity.
#'
#' @inheritParams ggplot2::scale_colour_gradient
#' @inherit scale_fill_okring_c return
#' @rdname scale_okray_c
#' @export
scale_color_okray_c <- scale_fact(scale_okray_c, "color")

#' @rdname scale_okray_c
#' @export
scale_colour_okray_c <- scale_fact(scale_okray_c, "colour")

#' @rdname scale_okray_c
#' @export
scale_fill_okray_c <- scale_fact(scale_okray_c, "fill")


#' Binned palettes from the OKLab ring
#'
#' @inheritParams scale_fill_okring_c
#' @inheritParams ggplot2::scale_colour_binned
#' @return a `ggproto` object of class `"ScaleBinned"`
#' @rdname scale_okring_b
#' @export
scale_fill_okring_b <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "coloursteps",
    aesthetics = "fill"
) {
  pally <- okramp(257, alpha, begin, end, direction, option)

  mypal <- scales::pal_gradient_n(pally, values)

  ggplot2::scale_fill_binned(
    palette = mypal,
    aesthetics = aesthetics,
    guide = guide,
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_b
#' @export
scale_colour_okring_b <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "coloursteps",
    aesthetics = "colour"
) {
  pally <- okramp(257, alpha, begin, end, direction, option)

  mypal <- scales::pal_gradient_n(pally, values)

  ggplot2::scale_fill_binned(
    palette = mypal,
    aesthetics = aesthetics,
    guide = guide,
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_b
#' @export
scale_color_okring_b <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "colorsteps",
    aesthetics = "color"
) {
  pally <- okramp(257, alpha, begin, end, direction, option)

  mypal <- scales::pal_gradient_n(pally, values)

  ggplot2::scale_fill_binned(
    palette = mypal,
    aesthetics = aesthetics,
    guide = guide,
    na.value = na.value,
    ...
  )
}

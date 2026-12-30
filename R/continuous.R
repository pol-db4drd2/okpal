#' Sequential palettes from the OKLab ring
#'
#' @param option `character`. `"cool"` or `"warm"`. Default `"cool"`.
#' @param na.value `character`. Hex code for color to represent `NA`. Default `"#00000000"` (transparent).
#' @inheritParams ggplot2::scale_fill_viridis_c
#' @return a `ggproto` object of class `"ScaleContinuous"`
#' @rdname scale_okring_c
#' @export
scale_fill_okring_c <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "colourbar",
    aesthetics = "fill"
) {
  assert_zones(alpha, "alpha")
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  pally <- okramp(257, alpha, begin, end, direction, option)

  ggplot2::continuous_scale(
    aesthetics,
    name = name,
    palette = scales::pal_gradient_n(pally, values),
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_okring_c
#' @export
scale_colour_okring_c <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "colourbar",
    aesthetics = "colour"
) {
  assert_zones(alpha, "alpha")
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  pally <- okramp(257, alpha, begin, end, direction, option)

  ggplot2::continuous_scale(
    aesthetics,
    name = name,
    palette = scales::pal_gradient_n(pally, values),
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname scale_okring_c
#' @export
scale_color_okring_c <- function(
    name = ggplot2::waiver(),
    ...,
    alpha = 1,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    values = NULL,
    na.value = "#00000000",
    guide = "colorbar",
    aesthetics = "color"
) {
  assert_zones(alpha, "alpha")
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  pally <- okramp(257, alpha, begin, end, direction, option)

  ggplot2::continuous_scale(
    aesthetics,
    name = name,
    palette = scales::pal_gradient_n(pally, values),
    na.value = na.value,
    guide = guide,
    ...
  )
}

okramp <- function(n, alpha, begin, end, direction, option = "cool") {
  d <- sign(direction)
  s <- as.numeric(option == "warm")
  S <- (-1)^s
  f <- S * d

  ell <- fr_to(n, L_MIN,           L_MAX, d, -d, begin, end)
  ach <- fr_to(n, H_MIN - 360 * s, H_MAX, d,  f, begin, end)
  cee <- rep(C_ALL, n)

  okcols(ell, cee, ach, alpha)
}

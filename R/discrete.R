#' Discrete palettes from the OKLab ring
#'
#' These palettes are for categories forming a progression from least to most (e.g. no education, primary school, secondary school, college and up). For unordered categories (e.g. married, never married, divorced, widowed) or where breaks between _successive_ categories are of primary interest (e.g. Windows 11, Windows 10, Windows 8, Windows 7, Windows Vista, etc.), see [`scale_color_okring_f`].
#'
#' @inheritParams scale_fill_okring_c
#' @return a `ggproto` object of class `"ScaleDiscrete"`
#' @rdname scale_okring_d
#' @export
scale_fill_okring_d <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    na.value = "#00000000",
    aesthetics = "fill"
) {
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  ggplot2::discrete_scale(
    aesthetics,
    name = name,
    palette = pal_ord(option, direction),
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_d
#' @export
scale_colour_okring_d <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    na.value = "#00000000",
    aesthetics = "colour"
) {
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  ggplot2::discrete_scale(
    aesthetics,
    name = name,
    palette = pal_ord(option, direction),
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_d
#' @export
scale_color_okring_d <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    na.value = "#00000000",
    aesthetics = "color"
) {
  assert_zone(begin, "begin")
  assert_zone(end,   "end")
  assert_numb(direction, "direction")
  assertthat::assert_that(direction != 0, msg = "`direction` must not equal 0")

  ggplot2::discrete_scale(
    aesthetics,
    name = name,
    palette = pal_ord(option, direction),
    na.value = na.value,
    ...
  )
}

pal_ord <- function(option, direction) {
  funny <- function(n) {colors_d(n, option = option, direction = direction)}

  scales::new_discrete_palette(funny, "colour")
}

colors_d <- function(n, option, direction) {
  spots <- dplyr::tibble(
    l = L_MAX - ((1:n) - 1/2) * (L_MAX - L_MIN) /  n,
    c = C_ALL,
    h = (H_MAX + (-1)^(option == "warm") * (1:n - 1/2) * (180 / n)) %% 360
  )

  z <- 1:n
  if(direction < 0) {z <- rev(z)}

  spots <- spots[z, , drop = FALSE]

  colourspace::oklch_to_hex(as.matrix(spots))
}

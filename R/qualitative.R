#' Qualitative palettes from the OKLab ring
#'
#' These palettes are for categories that are not ordered or whose order is not important in context. For categories considered as a progression, use `_d` rather than `_f` palettes.
#'
#' @param flip `logical`. Should second color be dark (`FALSE`) or light (`TRUE`)? Default `FALSE`. For even numbers of categories this is redundant with `direction`.
#' @inheritParams scale_fill_okring_c
#' @return a `ggproto` object of class `"ScaleDiscrete"`
#' @rdname scale_okring_f
#' @export
scale_fill_okring_f <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    flip = FALSE,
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
    palette = pal_zig(option, direction, flip),
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_f
#' @export
scale_colour_okring_f <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    flip = FALSE,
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
    palette = pal_zig(option, direction, flip),
    na.value = na.value,
    ...
  )
}

#' @rdname scale_okring_f
#' @export
scale_color_okring_f <- function(
    name = ggplot2::waiver(),
    ...,
    begin = 0,
    end = 1,
    direction = 1,
    option = "cool",
    flip = FALSE,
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
    palette = pal_zig(option, direction, flip),
    na.value = na.value,
    ...
  )
}

pal_zig <- function(option, direction, flip) {
  funny <- function(n) {colors_f(n, option = option, direction = direction, flip = flip)}

  scales::new_discrete_palette(funny, "colour")
}

colors_f <- function(n, option, direction, flip) {
  spots <- dplyr::tibble(
    l = L_MAX - ((1:n) - 1/2) * (L_MAX - L_MIN) /  n,
    c = C_ALL,
    h = (H_MAX + (-1)^(1:n + (option == "cool")) * (1:n - 1/2) * (180 / n)) %% 360
  )

  z <- zedify(n)
  if(flip) {z <- (n + 1) - z}
  if(direction < 0) {z <- rev(z)}

  spots <- spots[z, , drop = FALSE]

  colourspace::oklch_to_hex(as.matrix(spots))
}

# optimally scramble colors ordered by lightness to maintain contrast between adjacent hues
zedify <- function(n) {
  assert_numb(n)
  assertthat::assert_that(n == floor(n) & n > 0, msg = "`n` must be a natural number")

  if(n == 1) {return(1)}

  m <- ceiling(n / 2)

  if(n %% 2 == 0) { # the even case is easy
    u <- m:1
    d <- u + m
    z <- rbind(u, d)
    z <- as.numeric(z)
  } else if (n %% 4 == 1) {
    z <- c(0, rep(c(m - 1, -m - 1), (n - 1) / 4), m, -m + 1, rep(c(m + 1, -m + 1), (n - 1) / 4 - 1))
    z <- m + cumsum(z)
  } else {
    z <- c(0, rep(c(m - 1, -m - 1), (n - 1) / 4), m - 1, -m, rep(c(m + 1, -m + 1), (n - 1) / 4))
    z <- m + cumsum(z)
  }

  z
}

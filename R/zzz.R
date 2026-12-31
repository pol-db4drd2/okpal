#' @importFrom rlang .data

# constants
H_MIN <- 325
H_MAX <- H_MIN - 180
L_MAX <-  92 / 100
L_MIN <- L_MAX - 67 / 100
C_ALL <-  23 / 200

#' The exterior points in OKLab space of the sRGB gamut
#' @format a `matrix` of dimensions 402372 x 3 having columns `"l"`, `"a"`, and `"b"`
"ok_gamut"

# get 32-bit hex from OKlch and alpha in [0, 1]
okcols <- function(ell, cee, ach, alpha) {
  okhex <- colourspace::oklch_to_hex(cbind(ell, cee, ach))

  paste0(okhex, as.hexmode(round(alpha * 255)))
}


# set steps from and to
fr_to <- function(n, MIN, MAX, d, eff, begin, end) {
  x <- c(MIN, MAX)
  x <- if(d < 0) {rev(x)} else {x}

  x <- x + c(-1, 1) * eff * c(begin, 1 - end) * abs(diff(x))

  seq(x[[1]], x[[2]], length.out = n)
}

#' Trig functions in degrees
#' @param x `numeric`. An angle in degrees.
#' @return a `numeric` vector of the same length as `x`.
#' @export
#' @describeIn Cos cosine of x in degrees
Cos <- function(x) {cospi(x / 180)}
#' @describeIn Cos sine of x in decrees
Sin <- function(x) {sinpi(x / 180)}

assert_zones <- function(x, X) {
  assertthat::assert_that(
    is.numeric(x), all(is.finite(x)), all(x <= 1 & x >= 0),
    msg = glue::glue("`{X}` must be between 0 and 1")
  )
}

assert_zone <- function(x, X) {
  assert_zones(x, X)
  assert_numb(x, X)
}

assert_numb <- function(x, X) {
  assertthat::assert_that(
    is.numeric(x), length(x) == 1, is.finite(x),
    msg = glue::glue("`{X}` must be a single number")
  )
}


## code to prepare `ok_gamut` dataset goes here

rgb_shell <- function(de = 0, a = 255) {
  shell <- dplyr::bind_rows(
    tidyr::expand_grid(R = c(de, a), G = de:a,     B = de:a),
    tidyr::expand_grid(R = de:a,     G = c(de, a), B = de:a),
    tidyr::expand_grid(R = de:a,     G = de:a,     B = c(de, a))
  )

  dplyr::distinct(shell)
}

shell_0 <- rgb_shell()
shell_1 <- rgb_shell(1, 254)
shell_2 <- rgb_shell(2, 253)

oklab_0 <- colourspace::hex_to_oklab(colourspace::rgb_to_hex(shell_0))
oklab_1 <- colourspace::hex_to_oklab(colourspace::rgb_to_hex(shell_1))
oklab_2 <- colourspace::hex_to_oklab(colourspace::rgb_to_hex(shell_2))

oklab1f <- dplyr::as_tibble(oklab_1)
oklab1f <- dplyr::mutate(oklab1f, Q = dplyr::row_number() %% 8)
oklab1f <- dplyr::group_by(oklab1f, .data$Q)
oklab1f <- tidyr::nest(oklab1f)

cl <- parallel::makePSOCKcluster(8)
parallel::clusterExport(cl, "surrounded")

system.time({
  oklabf1 <- tryCatch({
    parallel::clusterApply(cl, oklab1f$data, interior, exterior = oklab_0)
  }, finally = parallel::stopCluster(cl))
})

oklabf1 <- dplyr::bind_rows(oklabf1)
oklabf1 <- dplyr::filter_out(oklabf1, .data$interior)
oklabf1 <- dplyr::group_by(oklabf1)
oklabf1 <- dplyr::select(oklabf1, tidyselect::all_of(c("l", "a", "b")))
oklabf1 <- as.matrix(oklabf1)

oklab01 <- rbind(oklab_0, oklabf1)

oklab2f <- dplyr::as_tibble(oklab_2)
oklab2f <- dplyr::mutate(oklab2f, Q = dplyr::row_number() %% 8)
oklab2f <- dplyr::group_by(oklab2f, .data$Q)
oklab2f <- tidyr::nest(oklab2f)

cl <- parallel::makePSOCKcluster(8)
parallel::clusterExport(cl, "surrounded")

system.time({
  oklabf2 <- tryCatch({
    parallel::clusterApply(cl, oklab2f$data, interior, exterior = oklab01)
  }, finally = parallel::stopCluster(cl))
})

oklabf2 <- dplyr::bind_rows(oklabf2)
oklabf2 <- dplyr::filter_out(oklabf2, .data$interior)
oklabf2 <- dplyr::group_by(oklabf2)
oklabf2 <- dplyr::select(oklabf2, tidyselect::all_of(c("l", "a", "b")))
oklabf2 <- as.matrix(oklabf2)

oklab02 <- rbind(oklab01, oklabf2)

ok_gamut <- oklab02


usethis::use_data(ok_gamut, overwrite = TRUE)

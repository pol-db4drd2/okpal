# a (coarse) search grid
enn <-  37 # number of colors around the wheel (plus one)
ach <- 115 + (-5:5) * 5 # h \in [90, 140] should be plenty
ell <- 95:75 / 100
del <- 75:55 / 100
cee <- 10    / 100

srch <- tidyr::expand_grid(enn, ach, ell, del, cee)
srch <- dplyr::group_by(srch, dplyr::across(tidyselect::everything()))

ring <- function(N, h, l, d, s) {
  x <- dplyr::tibble(
    L = l - (d - abs(seq(-d, d, length.out = N))),
    C = s,
    H = (h + seq(0, 1, length.out = N) * 360) %% 360
  )

  x <- dplyr::distinct(x)

  dplyr::rename_with(x, stringr::str_to_lower)
}

find_ints <- function(pars) {
  rings <- dplyr::mutate(pars, hues = list(ring(.data$enn, .data$ach, .data$ell, .data$del, .data$cee)))
  rings <- tidyr::unnest(rings, "hues")
  rings <- dplyr::mutate(rings, a = .data$c * Cos(.data$h), b = .data$c * Sin(.data$h))

  hues <- dplyr::group_by(rings)
  hues <- dplyr::select(hues, "l", "a", "b")
  hues <- dplyr::distinct(hues) # far more repeats than I expected

  hues <- dplyr::mutate(hues, Q = dplyr::row_number() %% 8)
  hues <- dplyr::group_by(hues, .data$Q)
  hues <- tidyr::nest(hues)

  cl <- parallel::makeCluster(8)
  parallel::clusterExport(cl, "surrounded")

  ints <- tryCatch({parallel::clusterApply(cl, hues$data, interior, exterior = ok_gamut)}, finally = {parallel::stopCluster(cl)})
  ints <- dplyr::bind_rows(ints)

  rings <- dplyr::left_join(rings, ints)

  dplyr::summarise(rings, yes = all(.data$interior), pct = mean(.data$interior), .groups = "drop")
}

system.time(iter1 <- find_ints(srch)) # 15 min?
good1 <- dplyr::filter(iter1, .data$yes)

pars1 <- dplyr::select(good1, tidyselect::any_of(colnames(srch)))
pars1 <- dplyr::mutate(pars1, cee = 0.11)
pars1 <- dplyr::group_by(pars1, dplyr::across(tidyselect::everything()))

system.time(iter2 <- find_ints(pars1))
good2 <- dplyr::filter(iter2, .data$yes)


fine <- tidyr::expand_grid(
  enn = 73,
  ach = 135:145,
  ell = 176:184 / 200,
  del = 128:138 / 200,
  cee =  22:23  / 200
)
fine <- dplyr::group_by(fine, dplyr::across(tidyselect::everything()))

system.time(iterF <- find_ints(fine)) # took a few minutes. fewer repeats I think
goodF <- dplyr::filter(iterF, .data$yes)

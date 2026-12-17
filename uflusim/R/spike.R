# SPDX-License-Identifier: GPL-3.0-or-later

#' Spike diagnostics
#'
#' Runs a seeded rbinom_chain and reports versions, so the same call can be
#' compared natively and in webR.
#' @param seed RNG seed
#' @export
spike_info <- function(seed = 2027L) {
  set.seed(seed)
  draws <- rbinom_chain(145700L, 0.05, 20L)
  list(
    uflusim = as.character(utils::packageVersion("uflusim")),
    r_version = R.version.string,
    platform = R.version$platform,
    seed = seed,
    draws = draws,
    checksum = sum(draws * seq_along(draws))
  )
}

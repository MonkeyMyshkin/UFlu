# SPDX-License-Identifier: GPL-3.0-or-later

#' Reproducibility fixture
#'
#' Plays a fixed 26-week game (lockdown in weeks 8-12, hospital overload from
#' week 7) with a fixed seed, one week per call, and returns checksums of the
#' daily infections and the final state. Used to confirm that native R and
#' webR give identical epidemics.
#' @return Named numeric vector of checksums.
#' @export
seir2_fixture <- function() {
  p <- seir2_params(N = 145700, R0 = 1.5)
  set.seed(2027)
  st <- seir2_init(p, infectious = c(20, 0))
  inc <- numeric(0)
  for (w in 1:26) {
    r <- seir2_simulate(p, st, 7,
                        mult_sus = if (w %in% 8:12) c(0.15, 0.15) else c(1, 1),
                        mort_mult = if (w > 6) c(10, 10) else c(1, 1))
    st <- r$state
    inc <- c(inc, r$daily$inf_low + r$daily$inf_high)
  }
  c(infections = sum(inc), incidence_checksum = sum(inc * seq_along(inc)),
    state_checksum = sum(st * seq_along(st)), deaths = sum(seir2_totals(p, st)["D", ]))
}

# Tests for the two-group SEIR simulator (PLAN.md section 3.3).

proto <- function(...) seir2_params(N = 145700, R0 = 1.5, ...)

total_alive_dead <- function(p, state) sum(seir2_totals(p, state))

# ---- parameters -------------------------------------------------------------

test_that("R0 calibration gives the requested R0", {
  expect_equal(proto()$R0, 1.5)
  expect_equal(proto()$beta[1, 1], 0.5)          # beta0 = R0 / infectious_mean when homogeneous
  p2 <- seir2_params(N = 1e5, R0 = 2, rel_susceptibility = c(1, 3), prop_high = 0.3)
  expect_equal(p2$R0, 2)
  expect_equal(p2$beta["high", "low"] / p2$beta["low", "low"], 3)
  # infectiousness is the same for both groups: columns equal
  expect_equal(p2$beta[, "low"], p2$beta[, "high"])
})

test_that("parameter checks catch bad input", {
  expect_error(seir2_params(N = 1000, R0 = 1.5, latent_shape = 1.5), "whole number")
  expect_error(seir2_params(N = 1000, R0 = 1.5, beta0 = 0.5), "exactly one")
  expect_error(seir2_params(N = 1000), "exactly one")
  expect_error(seir2_params(N = 1000, R0 = 1.5, ifr = c(0.1, 2)), "ifr")
  expect_error(seir2_params(N = 1000, R0 = 1.5, latent_mean = 0.5, latent_shape = 4, substeps = 4),
               "substeps")
  expect_error(seir2_init(proto(), infectious = c(200000, 0)), "More seeds")
})

test_that("state layout and initial state are as documented", {
  p <- proto()
  s <- seir2_init(p, infectious = c(3, 0))
  expect_length(s, 2 * (2 + 2 + 3))
  expect_equal(names(s)[1:7], c("S_low", "E1_low", "E2_low", "I1_low", "I2_low", "R_low", "D_low"))
  expect_equal(sum(s), 145700)
  expect_equal(seir2_totals(p, s)["I", "low"], 3)
  expect_equal(p$n[["high"]], round(145700 * 0.2))
})

# ---- conservation and validity ----------------------------------------------

test_that("population is conserved and nothing goes negative", {
  set.seed(42)
  for (i in 1:20) {
    p <- seir2_params(N = sample(100:200000, 1), R0 = runif(1, 0.5, 4),
                      prop_high = runif(1, 0, 0.5),
                      latent_shape = sample(1:4, 1), infectious_shape = sample(1:4, 1),
                      ifr = runif(2, 0, 0.5), substeps = 8)
    s <- seir2_init(p, infectious = c(5, 1))
    r <- seir2_simulate(p, s, 120, mult_sus = runif(2), mort_mult = runif(2, 1, 5))
    expect_equal(sum(r$state), p$N)
    expect_true(all(r$state >= 0))
    expect_true(all(r$state == round(r$state)))
    expect_true(all(as.matrix(r$daily) >= 0))
  }
})

test_that("daily output is consistent with the state change", {
  set.seed(7)
  p <- proto(ifr = c(0.01, 0.2))
  s0 <- seir2_init(p)
  r <- seir2_simulate(p, s0, 150)
  t0 <- seir2_totals(p, s0); t1 <- seir2_totals(p, r$state)
  expect_equal(colSums(r$daily[, c("inf_low", "inf_high")]), unname(t0["S", ] - t1["S", ]),
               ignore_attr = TRUE)
  expect_equal(colSums(r$daily[, c("death_low", "death_high")]), unname(t1["D", ]),
               ignore_attr = TRUE)
  expect_equal(colSums(r$daily[, c("exit_low", "exit_high")]),
               unname(t1["R", ] + t1["D", ] - t0["R", ] - t0["D", ]), ignore_attr = TRUE)
  expect_equal(unlist(r$daily[150, c("I_low", "I_high")]), t1["I", ], ignore_attr = TRUE)
  expect_equal(r$daily$day, 1:150)
})

# ---- reproducibility ----------------------------------------------------------

test_that("runs are reproducible with set.seed, and splitting a run changes nothing", {
  p <- proto(); s0 <- seir2_init(p)
  set.seed(99); a <- seir2_simulate(p, s0, 140)
  set.seed(99); b <- seir2_simulate(p, s0, 140)
  expect_identical(a, b)
  # Engine calls one reporting interval at a time: same draws, same result
  set.seed(99)
  st <- s0; parts <- list()
  for (w in 1:20) { r <- seir2_simulate(p, st, 7); st <- r$state; parts[[w]] <- r$daily }
  expect_identical(st, a$state)
  expect_equal(unname(as.matrix(do.call(rbind, parts))[, -1]), unname(as.matrix(a$daily))[, -1])
})

# ---- deterministic limit and theory -----------------------------------------

test_that("deterministic final size matches the final-size equation", {
  for (R0 in c(1.5, 2.5)) {
    p <- seir2_params(N = 1e6, R0 = R0, ifr = c(0, 0))
    d <- seir2_simulate(p, seir2_init(p, infectious = c(10, 0)), 600, stochastic = FALSE)
    z <- 1 - sum(seir2_totals(p, d$state)["S", ]) / p$N
    z_theory <- stats::uniroot(function(z) z - 1 + exp(-R0 * z), c(1e-3, 1))$root
    expect_equal(z, z_theory, tolerance = 0.005)
  }
})

test_that("large-population stochastic mean matches the deterministic model", {
  skip_on_cran()
  set.seed(2027)
  p <- seir2_params(N = 1e6, R0 = 1.5)
  s0 <- seir2_init(p, infectious = c(500, 0))
  det <- seir2_simulate(p, s0, 250, stochastic = FALSE)$daily
  runs <- replicate(30, seir2_simulate(p, s0, 250)$daily$inf_low + 0)
  m <- rowMeans(runs)
  det_inc <- det$inf_low
  expect_equal(sum(m), sum(det_inc), tolerance = 0.01)
  expect_lte(abs(which.max(m) - which.max(det_inc)), 3)
  expect_equal(max(m), max(det_inc), tolerance = 0.05)
})

test_that("early growth rate matches theory", {
  p <- seir2_params(N = 1e8, R0 = 1.5)
  d <- seir2_simulate(p, seir2_init(p, infectious = c(1000, 0)), 120, stochastic = FALSE)$daily
  inc <- d$inf_low + d$inf_high
  days <- 10:30                                   # past the start-up transient, < 0.1% infected
  r_fit <- unname(coef(lm(log(inc[days]) ~ days))[2])
  expect_equal(r_fit, seir2_growth_rate(p), tolerance = 0.005)
  expect_equal(r_fit, seir2_growth_rate(p, "continuous"), tolerance = 0.05)
})

test_that("latent and infectious periods have exactly the specified means", {
  # A period of shape k is the sum of k stages, each lasting a geometric
  # number of steps (success prob p = k dt / mu), so its mean is exactly mu.
  # The model reports an exit in day ceiling(steps / substeps); compare the
  # model's daily exits with that exact distribution.
  period_by_day <- function(k, mu, substeps, max_days = 150) {
    dt <- 1 / substeps; p <- k * dt / mu
    n <- max_days * substeps
    stage <- dgeom(0:(n - 1), p)                     # P(steps = 1..n), shifted
    pmf <- c(0, stage)                               # index i+1 = i steps
    tot <- c(1, rep(0, n))                           # 0 steps with prob 1
    for (j in seq_len(k)) tot <- stats::convolve(tot, rev(pmf), type = "open")[seq_len(n + 1)]
    mean_time <- sum((0:n) * tot) * dt
    by_day <- tapply(tot[-1], ceiling((1:n) / substeps), sum)
    list(mean = mean_time, by_day = as.numeric(by_day))
  }
  for (shape in c(1, 2, 3)) {
    p <- seir2_params(N = 1e6, beta0 = 0, latent_mean = 2, latent_shape = shape,
                      infectious_mean = 3, infectious_shape = shape, ifr = c(0, 0))
    lat <- period_by_day(shape, 2, p$substeps)
    inf <- period_by_day(shape, 3, p$substeps)
    expect_equal(lat$mean, 2, tolerance = 1e-6)
    expect_equal(inf$mean, 3, tolerance = 1e-6)
    # Cohort entering E1 at time 0
    d <- seir2_simulate(p, seir2_init(p, infectious = c(0, 0), exposed = c(1e5, 0)),
                        150, stochastic = FALSE)$daily
    expect_equal(d$onset_low / 1e5, lat$by_day, tolerance = 1e-8)
    # Cohort entering I1 at time 0
    d <- seir2_simulate(p, seir2_init(p, infectious = c(1e5, 0)), 150, stochastic = FALSE)$daily
    expect_equal(d$exit_low / 1e5, inf$by_day, tolerance = 1e-8)
  }
})

test_that("chance fade-out matches branching-process theory", {
  skip_on_cran()
  set.seed(11)
  p <- proto()
  n <- 1500
  faded <- replicate(n, {
    r <- seir2_simulate(p, seir2_init(p, infectious = c(3, 0)), 120)
    sum(seir2_totals(p, r$state)[c("R", "D"), ]) < 500
  })
  q <- seir2_extinction_prob(p, seeds = 3)
  se <- sqrt(q * (1 - q) / n)
  expect_lt(abs(mean(faded) - q), 3.5 * se)
  expect_gt(seir2_extinction_prob(p, 1), q)                 # fewer seeds, more fade-out
  expect_equal(seir2_extinction_prob(seir2_params(N = 1e4, R0 = 0.9)), 1)
})

# ---- interventions, mortality and edge cases -------------------------------

test_that("susceptibility multipliers act on the right group", {
  set.seed(3)
  p <- proto()
  s <- seir2_init(p, infectious = c(500, 0))
  r <- seir2_simulate(p, s, 60, mult_sus = c(1, 0))
  expect_equal(sum(r$daily$inf_high), 0)
  expect_gt(sum(r$daily$inf_low), 0)
  r <- seir2_simulate(p, s, 60, mult_sus = c(0, 0))
  expect_equal(sum(r$daily$inf_low + r$daily$inf_high), 0)
  # Lockdown-sized cut brings effective R below 1: far fewer infections
  d_free <- seir2_simulate(p, s, 60, stochastic = FALSE)$daily
  d_lock <- seir2_simulate(p, s, 60, mult_sus = c(0.15, 0.15), stochastic = FALSE)$daily
  expect_lt(sum(d_lock$inf_low), 0.2 * sum(d_free$inf_low))
})

test_that("deaths follow the IFR, scaled by the mortality multiplier and capped at 1", {
  p <- seir2_params(N = 1e6, beta0 = 0, ifr = c(0.01, 0.2))
  s <- seir2_init(p, infectious = c(1e5, 1e5))
  d <- seir2_simulate(p, s, 100, stochastic = FALSE)$daily
  expect_equal(sum(d$death_low) / sum(d$exit_low), 0.01)
  expect_equal(sum(d$death_high) / sum(d$exit_high), 0.2)
  d <- seir2_simulate(p, s, 100, mort_mult = c(10, 10), stochastic = FALSE)$daily
  expect_equal(sum(d$death_low) / sum(d$exit_low), 0.1)
  expect_equal(sum(d$death_high) / sum(d$exit_high), 1)
  set.seed(5)
  r <- seir2_simulate(p, s, 100, mort_mult = c(10, 10))
  expect_equal(seir2_totals(p, r$state)["R", "high"], 0)
})

test_that("edge cases behave", {
  p <- proto()
  s <- seir2_init(p, infectious = c(0, 0))
  r <- seir2_simulate(p, s, 30)
  expect_identical(r$state, s)
  r <- seir2_simulate(p, seir2_init(p), 0)
  expect_equal(nrow(r$daily), 0)
  expect_equal(r$state, seir2_init(p))
  expect_error(seir2_simulate(p, seir2_init(p)[-1], 5), "state has length")
  # everyone infected at once: no crash, everyone ends R or D
  p2 <- seir2_params(N = 1000, R0 = 10)
  r <- seir2_simulate(p2, seir2_init(p2, infectious = c(800, 200)), 100)
  expect_equal(sum(seir2_totals(p2, r$state)[c("R", "D"), ]), 1000)
})

test_that("the registry exposes the simulator", {
  sims <- simulators()
  expect_true("seir2_erlang" %in% names(sims))
  sim <- sims$seir2_erlang
  p <- sim$params(N = 1000, R0 = 1.5)
  expect_named(sim$simulate(p, sim$init(p), 7), c("state", "daily"))
})

test_that("a full prototype-length game runs fast enough for the master's replicates", {
  skip_on_cran()
  p <- proto(); s <- seir2_init(p)
  t <- system.time(for (i in 1:200) seir2_simulate(p, s, 182))[["elapsed"]]
  expect_lt(t, 2)
})

test_that("the discrete-time model tracks the continuous-time Erlang SEIR ODE", {
  skip_if_not_installed("deSolve")
  for (shape in 1:3) {
    p <- seir2_params(N = 145700, R0 = 1.5, latent_shape = shape, infectious_shape = shape,
                      ifr = c(0, 0))
    o <- ode_seir2(p, c(3, 0), 300)
    r <- seir2_simulate(p, seir2_init(p), 300, stochastic = FALSE)
    prev <- r$daily$I_low + r$daily$I_high
    expect_lte(abs(which.max(prev) - which.max(o$prevalence)), 2)
    expect_equal(max(prev), max(o$prevalence), tolerance = 0.01)
    expect_equal(1 - sum(seir2_totals(p, r$state)["S", ]) / p$N, o$final_size, tolerance = 0.001)
  }
})

test_that("the seeded fixture game is unchanged (also compared against webR)", {
  # Recorded natively (R 4.5.1, aarch64-apple-darwin20). Phase 1 confirms the
  # webR build of the same version returns identical values.
  expect_equal(seir2_fixture(),
               c(infections = 8237, incidence_checksum = 329377,
                 state_checksum = 391099, deaths = 134))
})

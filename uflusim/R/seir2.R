# SPDX-License-Identifier: GPL-3.0-or-later
#
# Two-group (low/high risk) SEIR model with Erlang latent and infectious
# periods: parameters, initial state, simulation and theory.

SEIR2_GROUPS <- c("low", "high")

#' Parameters for the two-group SEIR model
#'
#' Builds and checks the parameter set used by [seir2_simulate()]. The 2 x 2
#' transmission matrix is either given directly (`beta`) or built from a
#' baseline rate and relative susceptibilities:
#' `beta[g, h] = beta0 * rel_susceptibility[g]`, so groups differ only in
#' susceptibility (and mortality), not infectiousness. Give exactly one of
#' `R0`, `beta0` or `beta`; with `R0`, `beta0` is solved from the
#' next-generation matrix `K[g, h] = beta[g, h] * p[g] * infectious_mean`.
#'
#' @param N total population size.
#' @param prop_high proportion of the population in the high-risk group.
#' @param R0 basic reproduction number (dominant eigenvalue of `K`).
#' @param beta0 baseline transmission rate per day.
#' @param beta optional full 2 x 2 transmission matrix (rows = susceptible
#'   group, columns = infectious group; order low, high).
#' @param latent_mean,infectious_mean mean latent and infectious periods (days).
#' @param latent_shape,infectious_shape Erlang shape parameters (whole numbers >= 1).
#' @param rel_susceptibility relative susceptibility of the low and high groups.
#' @param ifr infection fatality probability for the low and high groups,
#'   applied when an infection ends.
#' @param substeps time steps per day. Must be at least
#'   `max(latent_shape / latent_mean, infectious_shape / infectious_mean)`;
#'   the default of 4 keeps the discrete-time error small.
#' @return An object of class `seir2_params`.
#' @export
seir2_params <- function(N, prop_high = 0.2, R0 = NULL, beta0 = NULL, beta = NULL,
                         latent_mean = 2, latent_shape = 2L,
                         infectious_mean = 3, infectious_shape = 2L,
                         rel_susceptibility = c(1, 1), ifr = c(1e-4, 1e-2),
                         substeps = 4L) {
  check_whole <- function(x, nm, min = 1) {
    if (length(x) != 1 || !is.numeric(x) || is.na(x) || x != round(x) || x < min) {
      stop(sprintf("`%s` must be a whole number >= %d", nm, min), call. = FALSE)
    }
    as.integer(x)
  }
  check_pos <- function(x, nm) {
    if (length(x) != 1 || !is.numeric(x) || is.na(x) || x <= 0) {
      stop(sprintf("`%s` must be a positive number", nm), call. = FALSE)
    }
    x
  }
  N <- check_whole(N, "N")
  kE <- check_whole(latent_shape, "latent_shape")
  kI <- check_whole(infectious_shape, "infectious_shape")
  substeps <- check_whole(substeps, "substeps")
  muE <- check_pos(latent_mean, "latent_mean")
  muI <- check_pos(infectious_mean, "infectious_mean")
  if (!is.numeric(prop_high) || length(prop_high) != 1 || prop_high < 0 || prop_high > 1) {
    stop("`prop_high` must be between 0 and 1", call. = FALSE)
  }
  if (length(ifr) != 2 || any(ifr < 0 | ifr > 1)) {
    stop("`ifr` must be two probabilities (low, high)", call. = FALSE)
  }
  if (length(rel_susceptibility) != 2 || any(rel_susceptibility < 0)) {
    stop("`rel_susceptibility` must be two non-negative numbers (low, high)", call. = FALSE)
  }
  needed <- max(kE / muE, kI / muI)
  if (substeps < needed) {
    stop(sprintf("`substeps` must be at least %d for these periods and shapes", ceiling(needed)),
         call. = FALSE)
  }

  n_high <- round(N * prop_high)
  n <- c(low = N - n_high, high = n_high)
  p <- n / N

  given <- c(R0 = !is.null(R0), beta0 = !is.null(beta0), beta = !is.null(beta))
  if (sum(given) != 1) stop("Give exactly one of `R0`, `beta0` or `beta`", call. = FALSE)
  if (!is.null(beta)) {
    beta <- as.matrix(beta)
    if (!identical(dim(beta), c(2L, 2L)) || any(beta < 0)) {
      stop("`beta` must be a non-negative 2 x 2 matrix", call. = FALSE)
    }
  } else {
    shape <- matrix(rel_susceptibility, 2, 2)   # row g = rel_susceptibility[g]
    if (is.null(beta0)) {
      r_unit <- seir2_r0_matrix(shape, p, muI)
      if (r_unit == 0) stop("R0 cannot be reached when all susceptibilities are 0", call. = FALSE)
      beta0 <- check_pos(R0, "R0") / r_unit
    }
    if (length(beta0) != 1 || !is.numeric(beta0) || is.na(beta0) || beta0 < 0) {
      stop("`beta0` must be a non-negative number", call. = FALSE)
    }
    beta <- beta0 * shape
  }
  dimnames(beta) <- list(susceptible = SEIR2_GROUPS, infectious = SEIR2_GROUPS)

  structure(list(
    N = N, n = n, prop = p, beta = beta,
    latent_mean = muE, latent_shape = kE,
    infectious_mean = muI, infectious_shape = kI,
    rel_susceptibility = stats::setNames(rel_susceptibility, SEIR2_GROUPS),
    ifr = stats::setNames(ifr, SEIR2_GROUPS),
    substeps = substeps,
    R0 = seir2_r0_matrix(beta, p, muI)
  ), class = "seir2_params")
}

seir2_r0_matrix <- function(beta, p, muI) {
  K <- beta * p * muI            # K[g, h] = beta[g, h] * p[g] * muI
  max(Mod(eigen(K, only.values = TRUE)$values))
}

#' @export
print.seir2_params <- function(x, ...) {
  cat("<seir2_params> two-group SEIR, Erlang periods\n")
  cat(sprintf("  N = %d (low %d, high %d)   R0 = %.3f\n", x$N, x$n[[1]], x$n[[2]], x$R0))
  cat(sprintf("  latent: mean %.2f d, shape %d   infectious: mean %.2f d, shape %d\n",
              x$latent_mean, x$latent_shape, x$infectious_mean, x$infectious_shape))
  cat(sprintf("  IFR low %.4g, high %.4g   substeps/day %d\n", x$ifr[[1]], x$ifr[[2]], x$substeps))
  cat("  beta:\n"); print(round(x$beta, 4))
  invisible(x)
}

#' Names of the state vector
#'
#' @param params a [seir2_params()] object.
#' @return Character vector: `S`, `E1..Ek`, `I1..Ik`, `R`, `D` for each group.
#' @export
seir2_state_names <- function(params) {
  one <- c("S", paste0("E", seq_len(params$latent_shape)),
           paste0("I", seq_len(params$infectious_shape)), "R", "D")
  as.vector(t(outer(SEIR2_GROUPS, one, function(g, s) paste0(s, "_", g))))
}

#' Initial state
#'
#' Everyone susceptible except the seeds, which start at the beginning of
#' their latent (`exposed`) or infectious (`infectious`) period.
#'
#' @param params a [seir2_params()] object.
#' @param infectious,exposed seeds in the low and high groups.
#' @return Named numeric state vector.
#' @export
seir2_init <- function(params, infectious = c(3, 0), exposed = c(0, 0)) {
  stopifnot(length(infectious) == 2, length(exposed) == 2,
            all(infectious >= 0), all(exposed >= 0))
  if (any(infectious + exposed > params$n)) stop("More seeds than people in a group", call. = FALSE)
  kE <- params$latent_shape; kI <- params$infectious_shape
  block <- kE + kI + 3
  x <- numeric(2 * block)
  for (g in 1:2) {
    b <- (g - 1) * block
    x[b + 1] <- params$n[[g]] - infectious[g] - exposed[g]
    x[b + 2] <- exposed[g]
    x[b + 2 + kE] <- infectious[g]
  }
  stats::setNames(x, seir2_state_names(params))
}

#' Simulate the two-group SEIR model
#'
#' Advances the state by `days` days. Interventions and events act through
#' `mult_sus` (multiplies the force of infection on each group's
#' susceptibles) and `mort_mult` (multiplies each group's IFR); they are held
#' constant for the call, so a game engine calls this once per reporting
#' interval. Uses R's random number generator, so [set.seed()] makes runs
#' reproducible, natively and in webR.
#'
#' @param params a [seir2_params()] object.
#' @param state state vector from [seir2_init()] or a previous call.
#' @param days number of days to simulate.
#' @param mult_sus,mort_mult multipliers for the low and high groups.
#' @param stochastic `FALSE` replaces random draws with their expectations
#'   (the deterministic large-population limit of the same model).
#' @return A list with `state` (the new state) and `daily`, a data frame with
#'   one row per day: new infections (`inf_*`), onsets of infectiousness
#'   (`onset_*`), ends of infection (`exit_*` = recoveries + deaths), deaths
#'   (`death_*`), and the numbers latent (`E_*`) and infectious (`I_*`) at the
#'   end of the day.
#' @export
seir2_simulate <- function(params, state, days, mult_sus = c(1, 1), mort_mult = c(1, 1),
                           stochastic = TRUE) {
  stopifnot(inherits(params, "seir2_params"), length(mult_sus) == 2, length(mort_mult) == 2,
            all(mult_sus >= 0), all(mort_mult >= 0))
  res <- .seir2_cpp(state, params$beta,
                    params$latent_shape, params$infectious_shape,
                    params$latent_mean, params$infectious_mean,
                    unname(params$ifr), as.numeric(mult_sus), as.numeric(mort_mult),
                    as.integer(days), params$substeps, stochastic)
  names(res$state) <- names(state)
  res$daily <- as.data.frame(res$daily)
  res
}

#' Compartment totals
#'
#' @param params a [seir2_params()] object.
#' @param state a state vector.
#' @return Matrix with rows `S, E, I, R, D` and columns `low, high`.
#' @export
seir2_totals <- function(params, state) {
  kE <- params$latent_shape; kI <- params$infectious_shape
  block <- kE + kI + 3
  sapply(stats::setNames(1:2, SEIR2_GROUPS), function(g) {
    x <- state[(g - 1) * block + seq_len(block)]
    c(S = x[[1]], E = sum(x[1 + seq_len(kE)]), I = sum(x[1 + kE + seq_len(kI)]),
      R = x[[block - 1]], D = x[[block]])
  })
}

#' Early exponential growth rate
#'
#' @param params a [seir2_params()] object.
#' @param method `"discrete"` (exact for this model's time step, from the
#'   linearised one-step map) or `"continuous"` (the textbook Erlang SEIR value).
#' @return Growth rate per day.
#' @export
seir2_growth_rate <- function(params, method = c("discrete", "continuous")) {
  method <- match.arg(method)
  kE <- params$latent_shape; kI <- params$infectious_shape
  muE <- params$latent_mean; muI <- params$infectious_mean
  if (method == "continuous") {
    R0 <- params$R0
    f <- function(r) R0 * (1 + r * muE / kE)^(-kE) * (1 - (1 + r * muI / kI)^(-kI)) / (r * muI) - 1
    if (R0 <= 1) return(NA_real_)
    return(stats::uniroot(f, c(1e-8, 10), tol = 1e-12)$root)
  }
  dt <- 1 / params$substeps
  pE <- kE * dt / muE; pI <- kI * dt / muI
  m <- kE + kI
  M <- matrix(0, 2 * m, 2 * m)
  for (g in 1:2) {
    o <- (g - 1) * m
    for (j in seq_len(kE)) {
      M[o + j, o + j] <- 1 - pE
      M[o + if (j < kE) j + 1 else kE + 1, o + j] <- pE
    }
    for (j in seq_len(kI)) M[o + kE + j, o + kE + j] <- 1 - pI
    for (j in seq_len(kI - 1)) M[o + kE + j + 1, o + kE + j] <- pI
    for (h in 1:2) {      # new infections in g from infectious in h
      oh <- (h - 1) * m
      M[o + 1, oh + kE + seq_len(kI)] <- M[o + 1, oh + kE + seq_len(kI)] +
        params$beta[g, h] * params$prop[[g]] * dt
    }
  }
  log(max(Mod(eigen(M, only.values = TRUE)$values))) / dt
}

#' Probability that an outbreak dies out by chance
#'
#' Branching-process extinction probability early in an outbreak (when almost
#' everyone is susceptible), assuming all groups are equally infectious, as in
#' the prototype. Each infective infects a Poisson number of people per step;
#' with `method = "discrete"` the number of infectious steps follows this
#' model's time step, with `"continuous"` the infectious period is Erlang.
#'
#' @param params a [seir2_params()] object.
#' @param seeds number of people infectious at the start.
#' @param method `"discrete"` or `"continuous"`.
#' @return Probability that the outbreak goes extinct.
#' @export
seir2_extinction_prob <- function(params, seeds = 3, method = c("discrete", "continuous")) {
  method <- match.arg(method)
  R0 <- params$R0; kI <- params$infectious_shape; muI <- params$infectious_mean
  if (R0 <= 1) return(1)
  pgf <- if (method == "continuous") {
    function(s) (1 + R0 * (1 - s) / kI)^(-kI)
  } else {
    dt <- 1 / params$substeps; pI <- kI * dt / muI
    rate <- R0 / muI
    function(s) {
      z <- exp(rate * dt * (s - 1))                 # one step's offspring PGF
      (pI * z / (1 - (1 - pI) * z))^kI              # over a sum of kI geometric stages
    }
  }
  q <- stats::uniroot(function(s) pgf(s) - s, c(0, 1 - 1e-9), tol = 1e-12)$root
  q^seeds
}

#' Available epidemic simulators
#'
#' Scenarios name a simulator; this registry maps names to their functions.
#' @return A named list of simulators.
#' @export
simulators <- function() {
  list(
    seir2_erlang = list(
      name = "seir2_erlang",
      description = "Two-group (low/high risk) SEIR, Erlang periods, tau-leap",
      groups = SEIR2_GROUPS,
      params = seir2_params,
      init = seir2_init,
      simulate = seir2_simulate,
      totals = seir2_totals,
      from_scenario = seir2_from_scenario
    )
  )
}

# Build parameters and initial state from a validated scenario's
# population / parameters / initial blocks.
seir2_from_scenario <- function(sc) {
  pr <- sc$parameters %||% list()
  args <- lapply(pr, function(v) if (is.list(v)) unlist(v) else v)
  if (!is.null(pr$beta)) args$beta <- do.call(rbind, lapply(pr$beta, function(r) as.numeric(unlist(r))))
  args$N <- sc$population$N
  args$prop_high <- unlist(sc$population$prop)[[2]]
  params <- do.call(seir2_params, args)
  init <- seir2_init(params,
                     infectious = as.numeric(unlist(sc$initial$infectious)),
                     exposed = as.numeric(unlist(sc$initial$exposed %||% c(0, 0))))
  list(params = params, init = init)
}

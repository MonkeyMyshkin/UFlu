# SPDX-License-Identifier: GPL-3.0-or-later
#
# The UFlu game engine: plays a scenario one reporting interval at a time.
# Used by the student app (one decision per interval), by the master app's
# replicates of exemplar strategies, and to replay a student's game exactly.
#
# A game carries its own random-number state, so it is fully determined by
# (uflusim version, scenario file, seed, choices), whatever else the app does
# with R's random numbers in between.

ENGINE_WEEKLY_COLS <- c("week", "true_cases", "reported_cases", "infections",
                        "infections_low", "infections_high", "deaths_low", "deaths_high",
                        "prevalence", "prevalence_peak",
                        "cost_interventions", "cost_cases", "cost_deaths")

# ---- random-number isolation -------------------------------------------------

with_game_rng <- function(rng, expr) {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (had) saved <- get(".Random.seed", envir = genv, inherits = FALSE)
  on.exit({
    if (had) assign(".Random.seed", saved, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  })
  assign(".Random.seed", rng, envir = genv)
  value <- force(expr)
  list(value = value, rng = get(".Random.seed", envir = genv, inherits = FALSE))
}

seed_rng <- function(seed) {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (had) saved <- get(".Random.seed", envir = genv, inherits = FALSE)
  kinds <- RNGkind()
  on.exit({
    RNGkind(kinds[1], kinds[2], kinds[3])
    if (had) assign(".Random.seed", saved, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  })
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  get(".Random.seed", envir = genv, inherits = FALSE)
}

# ---- creating a game ------------------------------------------------------------

#' Start a new game
#'
#' @param scenario a [read_scenario()] object.
#' @param seed whole number that fixes all the game's random events. `NULL`
#'   picks one (recorded in the game, so it can be replayed).
#' @return An object of class `uflu_game`. Its `$last` element holds what
#'   happened at the start (e.g. events already in force).
#' @export
game_new <- function(scenario, seed = NULL) {
  stopifnot(inherits(scenario, "uflu_scenario"))
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max - 1L, 1)
  if (!is.numeric(seed) || length(seed) != 1 || is.na(seed) || seed != round(seed) ||
      abs(seed) > .Machine$integer.max) {
    stop("`seed` must be a whole number", call. = FALSE)
  }
  seed <- as.integer(seed)
  iv_ids <- vapply(scenario$interventions, `[[`, "", "id")
  ev_ids <- vapply(scenario$events, `[[`, "", "id")
  H <- as.integer(scenario$time$horizon_intervals)
  g <- list(
    scenario = scenario,
    seed = seed,
    rng = seed_rng(seed),
    days = as.integer(scenario$time$reporting_interval_days),
    horizon = H,
    iv_ids = iv_ids,
    ev_ids = ev_ids,
    x = scenario$init,
    week = 0L,
    policy = stats::setNames(rep(FALSE, length(iv_ids)), iv_ids),
    choices = matrix(FALSE, H, length(iv_ids), dimnames = list(NULL, iv_ids)),
    ev_active = stats::setNames(rep(FALSE, length(ev_ids)), ev_ids),
    ev_remaining = stats::setNames(rep(Inf, length(ev_ids)), ev_ids),
    ev_fired = stats::setNames(rep(0L, length(ev_ids)), ev_ids),
    ev_timeline = matrix(FALSE, H, length(ev_ids), dimnames = list(NULL, ev_ids)),
    report_queue = numeric(scenario$surveillance$reporting_delay_intervals),
    weekly = matrix(NA_real_, H, length(ENGINE_WEEKLY_COLS), dimnames = list(NULL, ENGINE_WEEKLY_COLS)),
    daily = vector("list", H),
    totals = c(cases = 0, reported = 0, deaths_low = 0, deaths_high = 0,
               cost_interventions = 0, cost_cases = 0, cost_deaths = 0),
    finished = FALSE,
    end_reason = NA_character_
  )
  class(g) <- "uflu_game"
  g$values <- game_values(g, reported = 0, true_cases = 0, new_deaths = 0, growth = NA_real_)
  # Events that are already in force at the start (thresholds, interval-1 schedules)
  upd <- update_events(g, at_start = TRUE)
  g <- upd$game
  g$last <- list(week = 0L, events_on = upd$on, events_off = upd$off, news = character())
  g
}

#' @export
print.uflu_game <- function(x, ...) {
  cat(sprintf("<uflu_game> %s, seed %d, week %d of %d%s\n", x$scenario$id, x$seed, x$week, x$horizon,
              if (x$finished) sprintf(" (finished: %s)", x$end_reason) else ""))
  cat("  policy:", if (any(x$policy)) paste(names(x$policy)[x$policy], collapse = ", ") else "none", "\n")
  cat(sprintf("  cases %s, deaths %s, cost %s\n", format(x$totals[["cases"]], big.mark = ","),
              format(x$totals[["deaths_low"]] + x$totals[["deaths_high"]], big.mark = ","),
              format_gbp(sum(x$totals[c("cost_interventions", "cost_cases", "cost_deaths")]))))
  invisible(x)
}

# ---- playing ---------------------------------------------------------------------

#' Set the interventions for the next interval
#'
#' @param game a `uflu_game`.
#' @param policy named logical (or 0/1) values for some or all intervention
#'   ids; interventions not named keep their current setting.
#' @return The updated game.
#' @export
game_set_policy <- function(game, policy) {
  stopifnot(inherits(game, "uflu_game"))
  if (game$finished) stop("The game has finished", call. = FALSE)
  policy <- unlist(policy)
  bad <- setdiff(names(policy), game$iv_ids)
  if (is.null(names(policy)) || length(bad)) {
    stop(sprintf("Unknown intervention%s: %s", if (length(bad) > 1) "s" else "",
                 paste(bad, collapse = ", ")), call. = FALSE)
  }
  game$policy[names(policy)] <- as.logical(policy)
  game
}

#' Play one reporting interval
#'
#' Applies the current interventions and active events, simulates the
#' interval, reports cases (with any under-reporting and delay), adds up
#' costs, updates events for the next interval, chooses the news, and checks
#' whether the game has ended.
#'
#' @param game a `uflu_game`.
#' @return The updated game. `$last` describes the interval just played:
#'   `news` (character vector), `events_on` / `events_off` (pop-ups: lists with
#'   `id`, `title`, `text`, `image`, `alt`) and `values` (the numbers behind
#'   the news). `$finished` and `$end_reason` say whether it is over.
#' @export
game_advance <- function(game) {
  stopifnot(inherits(game, "uflu_game"))
  if (game$finished) stop("The game has finished", call. = FALSE)
  sc <- game$scenario
  w <- game$week + 1L
  prev_policy <- if (w > 1) game$choices[w - 1L, ] else stats::setNames(rep(FALSE, length(game$iv_ids)), game$iv_ids)
  game$choices[w, ] <- game$policy
  game$ev_timeline[w, ] <- game$ev_active

  mult <- current_multipliers(game)

  res <- with_game_rng(game$rng, {
    sim <- seir2_simulate(sc$params, game$x, game$days,
                          mult_sus = mult$sus, mort_mult = mult$mort)
    d <- sim$daily
    true_cases <- switch(sc$surveillance$case_definition,
                         infection = sum(d$inf_low + d$inf_high),
                         onset = sum(d$onset_low + d$onset_high),
                         recovery = sum(d$exit_low + d$exit_high))
    caught <- stats::rbinom(1, true_cases, sc$surveillance$reporting_fraction)
    list(sim = sim, true_cases = true_cases, caught = caught)
  })
  game$rng <- res$rng
  sim <- res$value$sim
  d <- sim$daily
  game$x <- sim$state
  d$day <- d$day + (w - 1L) * game$days
  game$daily[[w]] <- d

  # Reporting delay: a queue of counts waiting to be published
  caught <- res$value$caught
  if (length(game$report_queue)) {
    reported <- game$report_queue[1]
    game$report_queue <- c(game$report_queue[-1], caught)
  } else {
    reported <- caught
  }
  true_cases <- res$value$true_cases

  # Costs
  iv_cost <- sum(vapply(sc$interventions, function(iv) if (game$policy[[iv$id]]) iv$cost_per_day else 0, 0)) * game$days
  case_count <- if (sc$outcomes$case_cost_basis == "reported_cases") reported else true_cases
  new_deaths <- c(sum(d$death_low), sum(d$death_high))
  cost_cases <- case_count * sc$outcomes$costs$per_case
  cost_deaths <- sum(new_deaths) * sc$outcomes$costs$per_death

  game$totals <- game$totals + c(true_cases, reported, new_deaths, iv_cost, cost_cases, cost_deaths)
  prevalence <- utils::tail(d$I_low + d$I_high, 1)
  game$weekly[w, ] <- c(w, true_cases, reported, sum(d$inf_low + d$inf_high),
                        sum(d$inf_low), sum(d$inf_high), new_deaths,
                        prevalence, max(d$I_low + d$I_high), iv_cost, cost_cases, cost_deaths)

  prev_reported <- if (w > 1) game$weekly[w - 1L, "reported_cases"] else NA_real_
  growth <- if (is.na(prev_reported) || prev_reported == 0) NA_real_ else reported / prev_reported - 1
  game$week <- w
  game$values <- game_values(game, reported = reported, true_cases = true_cases,
                             new_deaths = sum(new_deaths), growth = growth)

  # End of game?
  tot <- seir2_totals(sc$params, game$x)
  if (w >= game$horizon) {
    game$finished <- TRUE; game$end_reason <- "horizon"
  } else if (isTRUE(sc$time$end_on_extinction) && sum(tot[c("E", "I"), ]) == 0) {
    game$finished <- TRUE; game$end_reason <- "extinction"
  }

  # Events for the next interval (not needed once the game is over)
  ev_on <- list(); ev_off <- list()
  if (!game$finished) {
    upd <- update_events(game)
    game <- upd$game; ev_on <- upd$on; ev_off <- upd$off
  }

  # News: policy changes this interval, then the first matching headline
  vals <- c(game$values, horizon = game$horizon)
  news <- character()
  for (iv in sc$interventions) {
    turned_on <- game$policy[[iv$id]] && !prev_policy[[iv$id]]
    turned_off <- !game$policy[[iv$id]] && prev_policy[[iv$id]]
    if (turned_on && !is.null(iv$news_on)) news <- c(news, template_fill(iv$news_on, vals))
    if (turned_off && !is.null(iv$news_off)) news <- c(news, template_fill(iv$news_off, vals))
  }
  for (i in seq_along(sc$news)) {
    if (rule_eval(sc$rules$news[[i]], game$values)) {
      news <- c(news, template_fill(sc$news[[i]]$text, vals)); break
    }
  }

  game$last <- list(week = w, news = news, events_on = ev_on, events_off = ev_off,
                    values = game$values)
  game
}

current_multipliers <- function(game) {
  sc <- game$scenario
  groups <- sc$params$prop
  sus <- stats::setNames(rep(1, length(groups)), names(groups))
  mort <- sus
  apply_effect <- function(m, eff) {
    tg <- unlist(eff$target)
    m[tg] <- m[tg] * eff$value
    m
  }
  for (iv in sc$interventions) if (game$policy[[iv$id]]) sus <- apply_effect(sus, iv$effect)
  for (ev in sc$events) {
    if (game$ev_active[[ev$id]] && !is.null(ev$effect)) {
      if (ev$effect$type == "sus_multiplier") sus <- apply_effect(sus, ev$effect)
      else mort <- apply_effect(mort, ev$effect)
    }
  }
  list(sus = unname(sus), mort = unname(mort))
}

game_values <- function(game, reported, true_cases, new_deaths, growth) {
  sc <- game$scenario
  tot <- seir2_totals(sc$params, game$x)
  v <- list(
    week = game$week, interval = game$week,
    reported_cases = reported, true_cases = true_cases,
    prevalence = sum(tot["I", ]),
    deaths = sum(tot["D", ]), new_deaths = new_deaths,
    growth = growth, growth_pct = if (is.na(growth)) NA_real_ else 100 * growth,
    total_cases = game$totals[["cases"]],
    total_cost = sum(game$totals[c("cost_interventions", "cost_cases", "cost_deaths")])
  )
  for (id in game$iv_ids) v[[paste0("active.", id)]] <- as.numeric(game$policy[[id]])
  v
}

# Update which events are in force for the next interval. Returns the game
# and the pop-ups for events that started (`on`) or ended (`off`).
update_events <- function(game, at_start = FALSE) {
  sc <- game$scenario
  on <- list(); off <- list()
  next_week <- game$week + 1L
  popup <- function(ev, side) {
    m <- ev[[side]]
    list(id = ev$id, side = side, title = m$title,
         text = template_fill(m$text, c(game$values, horizon = game$horizon)),
         image = m$image, alt = m$alt)
  }
  for (ev in sc$events) {
    id <- ev$id
    was <- game$ev_active[[id]]
    now <- was
    # Timed events count down
    if (was && is.finite(game$ev_remaining[[id]]) && !at_start) {
      game$ev_remaining[[id]] <- game$ev_remaining[[id]] - 1
      if (game$ev_remaining[[id]] <= 0) now <- FALSE
    }
    rule <- sc$rules$events[[id]]
    if (ev$type == "threshold") {
      cond <- rule_eval(rule, game$values)
      if (!was && cond && (game$ev_fired[[id]] == 0 || isTRUE(ev$reversible))) now <- TRUE
      if (was && !cond && isTRUE(ev$reversible)) now <- FALSE
    } else if (ev$type == "scheduled") {
      due <- if (isTRUE(ev$`repeat`)) next_week %% ev$at_interval == 0 else next_week == ev$at_interval
      if (!now && due && (game$ev_fired[[id]] == 0 || isTRUE(ev$`repeat`))) {
        now <- TRUE
        game$ev_remaining[[id]] <- ev$duration_intervals %||% Inf
      }
    } else if (ev$type == "random" && !at_start && !was) {
      # (`!was`: an event that has just ended is off for at least one interval)
      allowed <- game$ev_fired[[id]] == 0 || isTRUE(ev$`repeat`)
      cond <- if (is.null(rule)) TRUE else rule_eval(rule, game$values)
      if (allowed && cond) {
        r <- with_game_rng(game$rng, stats::runif(1))
        game$rng <- r$rng
        if (r$value < ev$probability) {
          now <- TRUE
          game$ev_remaining[[id]] <- ev$duration_intervals %||% Inf
        }
      }
    }
    if (now && !was) {
      game$ev_fired[[id]] <- game$ev_fired[[id]] + 1L
      on[[length(on) + 1]] <- popup(ev, "on")
    }
    if (!now && was && !is.null(ev$off)) off[[length(off) + 1]] <- popup(ev, "off")
    game$ev_active[[id]] <- now
  }
  list(game = game, on = on, off = off)
}

# ---- results -------------------------------------------------------------------------

#' Weekly and daily results of a game
#'
#' @param game a `uflu_game`.
#' @return `game_weekly()`: data frame with one row per interval played
#'   (cases, deaths, prevalence, costs, and 0/1 columns for each intervention
#'   and event). `game_daily()`: the simulator's daily output for the whole game.
#' @export
game_weekly <- function(game) {
  n <- game$week
  if (n == 0) return(as.data.frame(game$weekly[0, , drop = FALSE]))
  out <- as.data.frame(game$weekly[seq_len(n), , drop = FALSE])
  ch <- game$choices[seq_len(n), , drop = FALSE] * 1L
  colnames(ch) <- paste0("policy.", colnames(ch))
  et <- game$ev_timeline[seq_len(n), , drop = FALSE] * 1L
  if (ncol(et)) colnames(et) <- paste0("event.", colnames(et))
  cbind(out, ch, et)
}

#' @rdname game_weekly
#' @export
game_daily <- function(game) {
  do.call(rbind, game$daily[seq_len(game$week)])
}

#' Summary of a game
#'
#' @param game a `uflu_game`.
#' @return A list: cases, reported cases, total infections, deaths (by group
#'   and total), costs (interventions, cases, deaths, total), weeks played,
#'   peak prevalence, weeks with each event in force, whether it finished and
#'   why, and the end screen (`good` / `bad`, decided by the scenario's
#'   `good_when` condition) once it has finished.
#' @export
game_summary <- function(game) {
  sc <- game$scenario
  t <- game$totals
  wk <- game$weekly[seq_len(game$week), , drop = FALSE]
  cost <- c(interventions = t[["cost_interventions"]], cases = t[["cost_cases"]],
            deaths = t[["cost_deaths"]])
  cost <- c(cost, total = sum(cost))
  end_screen <- NA_character_
  if (game$finished) {
    end_screen <- if (rule_eval(sc$rules$end, game$values)) "good" else "bad"
  }
  list(
    scenario = sc$id, seed = game$seed, weeks = game$week,
    cases = t[["cases"]], reported_cases = t[["reported"]],
    infections = sum(wk[, "infections"]),
    deaths = c(low = t[["deaths_low"]], high = t[["deaths_high"]], total = t[["deaths_low"]] + t[["deaths_high"]]),
    cost = cost,
    peak_prevalence = if (game$week) max(wk[, "prevalence_peak"]) else 0,
    event_weeks = colSums(game$ev_timeline[seq_len(game$week), , drop = FALSE]),
    intervention_weeks = colSums(game$choices[seq_len(game$week), , drop = FALSE]),
    finished = game$finished, end_reason = game$end_reason,
    faded_out = identical(game$end_reason, "extinction"),
    end_screen = end_screen
  )
}

#' Results to send to the instructor
#'
#' Everything the master app needs to show and to replay the game. Choices
#' and the seed, with the scenario hash and package version, determine the
#' game exactly.
#'
#' @param game a finished (or unfinished) `uflu_game`.
#' @param session class code.
#' @param nickname the student's anonymous nickname.
#' @param play_number how many games this student has played this session.
#' @return A list, ready for `jsonlite::toJSON(auto_unbox = TRUE)`.
#' @export
game_payload <- function(game, session = "", nickname = "", play_number = 1L) {
  s <- game_summary(game)
  wk <- game$weekly[seq_len(game$week), , drop = FALSE]
  ev_runs <- lapply(game$ev_ids, function(id) {
    on <- game$ev_timeline[seq_len(game$week), id]
    r <- rle(on); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
    lapply(which(r$values), function(k) list(id = id, on = starts[k], off = ends[k]))
  })
  list(
    schema = 1L,
    session = session, nickname = nickname, play_number = as.integer(play_number),
    uflusim_version = as.character(utils::packageVersion("uflusim")),
    scenario_id = game$scenario$id, scenario_version = game$scenario$version,
    scenario_hash = game$scenario$hash,
    seed = game$seed,
    weeks = game$week,
    # I() keeps length-1 vectors as JSON arrays under auto_unbox
    choices = lapply(as.data.frame(game$choices[seq_len(game$week), , drop = FALSE] * 1L),
                     function(v) I(as.integer(v))),
    events = unlist(ev_runs, recursive = FALSE),
    weekly = lapply(list(reported_cases = wk[, "reported_cases"], true_cases = wk[, "true_cases"],
                         infections = wk[, "infections"],
                         deaths = wk[, "deaths_low"] + wk[, "deaths_high"],
                         prevalence_peak = wk[, "prevalence_peak"],
                         cost = wk[, "cost_interventions"] + wk[, "cost_cases"] + wk[, "cost_deaths"]),
                    function(v) I(unname(v))),
    totals = list(cases = s$cases, reported_cases = s$reported_cases, infections = s$infections,
                  deaths = I(unname(s$deaths[c("low", "high")])), deaths_total = s$deaths[["total"]],
                  cost = as.list(s$cost)),
    finished = s$finished, end_reason = s$end_reason, faded_out = s$faded_out,
    end_screen = s$end_screen
  )
}

# ---- replay and strategies -------------------------------------------------

#' Play a game with fixed choices
#'
#' @param scenario a [read_scenario()] object.
#' @param choices logical/0-1 matrix (weeks x interventions, columns named by
#'   intervention id) or a named list of 0/1 vectors, as in [game_payload()].
#'   Weeks beyond its length keep the last setting.
#' @param seed the game's seed.
#' @return The finished `uflu_game`.
#' @export
game_play_choices <- function(scenario, choices, seed) {
  if (is.list(choices) && !is.data.frame(choices)) {
    choices <- do.call(cbind, lapply(choices, function(v) as.logical(unlist(v))))
  }
  choices <- as.matrix(choices)
  g <- game_new(scenario, seed)
  while (!g$finished) {
    w <- g$week + 1L
    if (w <= nrow(choices)) g <- game_set_policy(g, as.logical(choices[w, ]) |> stats::setNames(colnames(choices)))
    g <- game_advance(g)
  }
  g
}

#' Replay and verify a submitted game
#'
#' Re-plays a game from its payload (seed and choices) and checks that it
#' reproduces the submitted totals exactly.
#'
#' @param scenario the [read_scenario()] object the game was played on.
#' @param payload a payload list from [game_payload()] (or parsed from JSON).
#' @return A list: `verified` (`TRUE` if the replay matches), `reason` if
#'   not, and the replayed `game`.
#' @export
game_replay <- function(scenario, payload) {
  if (!identical(payload$scenario_hash, scenario$hash)) {
    return(list(verified = FALSE, reason = "scenario file differs from the one played", game = NULL))
  }
  ch <- payload$choices
  weeks <- as.integer(payload$weeks)
  g <- game_new(scenario, payload$seed)
  for (w in seq_len(weeks)) {
    if (g$finished) break
    g <- game_set_policy(g, vapply(ch, function(v) as.logical(unlist(v)[w]), logical(1)))
    g <- game_advance(g)
  }
  s <- game_summary(g)
  same <- g$week == weeks &&
    isTRUE(all.equal(s$cases, as.numeric(payload$totals$cases))) &&
    isTRUE(all.equal(unname(s$deaths[c("low", "high")]), as.numeric(unlist(payload$totals$deaths)))) &&
    isTRUE(all.equal(s$cost[["total"]], as.numeric(payload$totals$cost$total)))
  list(verified = same, reason = if (same) NA_character_ else "replay does not reproduce the submitted results",
       game = g)
}

#' Play an exemplar strategy
#'
#' At the start of each week the strategy sets each intervention: from its
#' fixed schedule, or by its rule (switch on when `on` holds, off when `off`
#' holds), judged on the previous week's figures as a decision-maker would
#' see them.
#'
#' @param scenario a [read_scenario()] object.
#' @param exemplar one element of `read_exemplars(...)$exemplars`.
#' @param seed the game's seed.
#' @return The finished `uflu_game`.
#' @export
play_strategy <- function(scenario, exemplar, seed) {
  g <- game_new(scenario, seed)
  rules <- exemplar$compiled_rules
  scheduled <- setdiff(colnames(exemplar$plan), names(rules))
  while (!g$finished) {
    w <- g$week + 1L
    pol <- exemplar$plan[w, scheduled]
    for (iv in names(rules)) {
      cur <- g$policy[[iv]]
      if (!cur && rule_eval(rules[[iv]]$on, g$values)) cur <- TRUE
      else if (cur && !is.null(rules[[iv]]$off) && rule_eval(rules[[iv]]$off, g$values)) cur <- FALSE
      pol[[iv]] <- cur
    }
    g <- game_set_policy(g, pol)
    g <- game_advance(g)
  }
  g
}

#' Run many replicates of a strategy
#'
#' @param scenario a [read_scenario()] object.
#' @param strategy an exemplar (from [read_exemplars()]) or a choices matrix /
#'   list (as for [game_play_choices()]), e.g. a student's choices.
#' @param n number of replicates.
#' @param seed first seed; replicate `i` uses `seed + i - 1`.
#' @return A list: `summary` (data frame, one row per replicate: seed, weeks,
#'   cases, deaths, costs, peak prevalence, faded out) and matrices
#'   (`n` x horizon, `NA` after a game ended) of weekly `reported_cases`,
#'   `true_cases` and `deaths`.
#' @export
run_replicates <- function(scenario, strategy, n = 500, seed = 1L) {
  H <- scenario$time$horizon_intervals
  rep_mat <- function() matrix(NA_real_, n, H)
  out <- list(reported_cases = rep_mat(), true_cases = rep_mat(), deaths = rep_mat())
  rows <- vector("list", n)
  is_exemplar <- is.list(strategy) && !is.null(strategy$plan)
  for (i in seq_len(n)) {
    s_i <- as.integer(seed) + i - 1L
    g <- if (is_exemplar) play_strategy(scenario, strategy, s_i) else game_play_choices(scenario, strategy, s_i)
    s <- game_summary(g)
    wk <- g$weekly[seq_len(g$week), , drop = FALSE]
    out$reported_cases[i, seq_len(g$week)] <- wk[, "reported_cases"]
    out$true_cases[i, seq_len(g$week)] <- wk[, "true_cases"]
    out$deaths[i, seq_len(g$week)] <- wk[, "deaths_low"] + wk[, "deaths_high"]
    rows[[i]] <- data.frame(seed = s_i, weeks = s$weeks, cases = s$cases, deaths = s$deaths[["total"]],
                            deaths_high = s$deaths[["high"]],
                            cost_interventions = s$cost[["interventions"]], cost_cases = s$cost[["cases"]],
                            cost_deaths = s$cost[["deaths"]], cost_total = s$cost[["total"]],
                            peak_prevalence = s$peak_prevalence, faded_out = s$faded_out)
  }
  c(list(summary = do.call(rbind, rows)), out)
}

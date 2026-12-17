# SPDX-License-Identifier: GPL-3.0-or-later
# Turning stored results into one row per game, for the class views and the
# "call on a student" picker.

# Weeks in force -> "3-10, 14-16" (en dash).
runs_text <- function(v) {
  v <- as.integer(unlist(v))
  if (!any(v == 1)) return("")
  r <- rle(v); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  k <- which(r$values == 1)
  paste(ifelse(starts[k] == ends[k], starts[k], paste0(starts[k], "\u2013", ends[k])), collapse = ", ")
}

n_runs <- function(v) { v <- as.integer(unlist(v)); sum(diff(c(0L, v)) == 1L) }

# rows: from db_submissions(); sc: the session's scenario.
# Returns list(games = data frame, payloads = list, iv = ids, iv_labels, ev = ids, ev_labels).
class_games <- function(rows, sc) {
  iv <- vapply(sc$interventions, `[[`, "", "id")
  iv_lab <- stats::setNames(vapply(sc$interventions, `[[`, "", "label"), iv)
  ev <- vapply(sc$events, `[[`, "", "id")
  ev_lab <- stats::setNames(vapply(sc$events, function(e) e$on$title %||% e$id, ""), ev)
  payloads <- lapply(rows$payload, function(x) tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL))
  # Skip anything that isn't a game payload (e.g. Phase 0 spike test rows)
  ok <- vapply(payloads, function(p) identical(as.integer(p$schema %||% NA), 1L), logical(1))
  rows <- rows[ok, , drop = FALSE]; payloads <- payloads[ok]
  num <- function(x) as.numeric(unlist(x %||% NA))[1]
  games <- lapply(seq_along(payloads), function(i) {
    p <- payloads[[i]]
    ch <- p$choices
    d <- data.frame(
      id = rows$id[[i]], nickname = rows$nickname[[i]], play = as.integer(num(p$play_number)),
      received_at = rows$received_at[[i]], source = rows$source[[i]],
      flags = rows$flags[[i]], verified = as.logical(rows$verified[[i]]),
      seed = num(p$seed), weeks = as.integer(num(p$weeks)),
      cases = num(p$totals$cases), reported = num(p$totals$reported_cases),
      infections = num(p$totals$infections), deaths = num(p$totals$deaths_total),
      cost = num(p$totals$cost$total), cost_interventions = num(p$totals$cost$interventions),
      faded_out = isTRUE(p$faded_out), end_screen = as.character(p$end_screen %||% NA),
      device = as.character(p$device %||% NA), join_route = as.character(p$join_route %||% NA),
      stringsAsFactors = FALSE)
    on_any <- FALSE
    pol <- character()
    for (x in iv) {
      v <- as.integer(unlist(ch[[x]] %||% 0L))
      d[[paste0("weeks_", x)]] <- sum(v)
      d[[paste0("first_", x)]] <- if (any(v == 1)) which(v == 1)[1] else NA_integer_
      d[[paste0("reimposed_", x)]] <- n_runs(v) >= 2
      if (any(v == 1)) { on_any <- TRUE; pol <- c(pol, paste(iv_lab[[x]], runs_text(v))) }
    }
    evs <- p$events %||% list()
    for (x in ev) {
      runs <- Filter(function(r) identical(r$id, x), evs)
      d[[paste0("event_", x)]] <- sum(vapply(runs, function(r) num(r$off) - num(r$on) + 1, numeric(1)))
    }
    d$never_intervened <- !on_any
    d$policy <- if (length(pol)) paste(pol, collapse = "; ") else "No measures"
    d
  })
  games <- if (length(games)) do.call(rbind, games) else NULL
  list(games = games, payloads = stats::setNames(payloads, rows$id), iv = iv, iv_labels = iv_lab,
       iv_cost = stats::setNames(vapply(sc$interventions, function(x) as.numeric(x$cost_per_day %||% 0), 0), iv),
       ev = ev, ev_labels = ev_lab)
}

# Which games to show: all, or each student's first or latest.
select_games <- function(games, which = c("all", "first", "latest")) {
  which <- match.arg(which)
  if (is.null(games) || !nrow(games) || which == "all") return(games)
  o <- order(games$nickname, games$play, games$id, decreasing = FALSE)
  g <- games[o, ]
  keep <- if (which == "first") !duplicated(g$nickname) else !duplicated(g$nickname, fromLast = TRUE)
  g <- g[keep, ]
  g[order(g$id), ]
}

# Games no other game beats on both deaths and cost (the best trade-offs).
pareto_front <- function(deaths, cost) {
  n <- length(deaths)
  vapply(seq_len(n), function(i) {
    !any(deaths <= deaths[i] & cost <= cost[i] & (deaths < deaths[i] | cost < cost[i]))
  }, logical(1))
}

# Short money format: £49m, £3.6bn.
gbp <- function(x) {
  s <- "\u00a3"
  ifelse(is.na(x), "\u2013",
  ifelse(abs(x) >= 1e9, paste0(s, formatC(x / 1e9, format = "f", digits = 1), "bn"),
  ifelse(abs(x) >= 1e6, paste0(s, formatC(x / 1e6, format = "f", digits = 0, big.mark = ","), "m"),
         paste0(s, formatC(x, format = "f", digits = 0, big.mark = ",")))))
}

fmt_n <- function(x) formatC(round(x), format = "d", big.mark = ",")

# Table for the class view and CSV export. Arrival order, never ranked.
class_table <- function(cg, games = cg$games, for_csv = FALSE) {
  if (is.null(games) || !nrow(games)) return(data.frame())
  if (for_csv) {
    out <- games[, c("nickname", "play", "received_at", "weeks", "cases", "reported", "infections",
                     "deaths", "cost", "cost_interventions", "faded_out", "end_screen", "policy",
                     grep("^(weeks|first|reimposed|event)_", names(games), value = TRUE),
                     "verified", "flags", "source", "device", "join_route", "seed")]
    return(out)
  }
  data.frame(
    Nickname = games$nickname, Game = games$play,
    Deaths = fmt_n(games$deaths), Cost = gbp(games$cost),
    `Measures (weeks)` = games$policy,
    Ended = ifelse(games$faded_out, paste("died out, week", games$weeks), paste("week", games$weeks)),
    Check = vapply(games$flags, function(f) if (nzchar(f)) paste("\u26a0", paste(flag_text(f), collapse = "; ")) else "\u2713", ""),
    check.names = FALSE)
}

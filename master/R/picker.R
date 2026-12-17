# SPDX-License-Identifier: GPL-3.0-or-later
# "Call on a student": filter games by the choices made or the outcome, then
# pick a nickname at random, skipping students already called.

picker_choices <- function(cg) {
  by_choice <- c("Anyone" = "any", "Never brought in any measure" = "never")
  for (x in cg$iv) {
    lab <- cg$iv_labels[[x]]
    by_choice <- c(by_choice, stats::setNames(
      paste0(c("used:", "started_by:", "reimposed:"), x),
      c(paste0("Used \u201c", lab, "\u201d"), paste0("Started \u201c", lab, "\u201d by week \u2026"),
        paste0("Lifted then re-imposed \u201c", lab, "\u201d"))))
  }
  by_outcome <- c("Most deaths (top quarter)" = "deaths_high", "Fewest deaths (bottom quarter)" = "deaths_low",
                  "Highest cost (top quarter)" = "cost_high", "Lowest cost (bottom quarter)" = "cost_low",
                  "Best trade-offs (no one did better on both)" = "pareto",
                  "Outbreak died out early" = "faded")
  for (x in cg$ev) by_outcome <- c(by_outcome, stats::setNames(paste0("event:", x), paste0("Had \u201c", cg$ev_labels[[x]], "\u201d")))
  by_outcome <- c(by_outcome, "Nearest the point clicked on the scatter plot" = "near")
  list("By choice" = as.list(by_choice), "By outcome" = as.list(by_outcome))
}

# Logical mask over games for a filter key. `week` is for "started_by";
# `point` (list(deaths, cost)) is for "near".
filter_games <- function(games, key, week = 8, point = NULL) {
  n <- nrow(games)
  if (!n) return(logical())
  q <- function(x, p) stats::quantile(x, p, names = FALSE, type = 7)
  parts <- strsplit(key, ":", fixed = TRUE)[[1]]
  kind <- parts[1]; arg <- if (length(parts) > 1) parts[2] else NULL
  switch(kind,
    any = rep(TRUE, n),
    never = games$never_intervened,
    used = games[[paste0("weeks_", arg)]] > 0,
    started_by = !is.na(games[[paste0("first_", arg)]]) & games[[paste0("first_", arg)]] <= week,
    reimposed = games[[paste0("reimposed_", arg)]],
    deaths_high = games$deaths >= q(games$deaths, 0.75),
    deaths_low = games$deaths <= q(games$deaths, 0.25),
    cost_high = games$cost >= q(games$cost, 0.75),
    cost_low = games$cost <= q(games$cost, 0.25),
    pareto = pareto_front(games$deaths, games$cost),
    faded = games$faded_out,
    event = games[[paste0("event_", arg)]] > 0,
    near = {
      if (is.null(point)) rep(FALSE, n) else {
        d <- (scatter_x(games$deaths) - scatter_x(point$deaths))^2 +
             (scatter_y(games$cost) - scatter_y(point$cost))^2
        d == min(d)
      }
    },
    rep(FALSE, n))
}

# Pick one game at random from the matching games, preferring students not
# yet called. Returns list(game = row or NULL, fresh = TRUE if the student
# had not been called yet, n = number of students matching).
pick_student <- function(games, mask, called = character()) {
  m <- games[mask %in% TRUE, , drop = FALSE]
  nicks <- unique(m$nickname)
  if (!length(nicks)) return(list(game = NULL, fresh = FALSE, n = 0L))
  fresh <- setdiff(nicks, called)
  pool <- if (length(fresh)) fresh else nicks
  who <- pool[sample.int(length(pool), 1)]
  rows <- m[m$nickname == who, , drop = FALSE]
  list(game = rows[nrow(rows), , drop = FALSE], fresh = length(fresh) > 0, n = length(nicks))
}

# One line describing a game, for the picker and the replay tab.
game_blurb <- function(g) {
  sprintf("%s deaths \u00b7 %s \u00b7 %s \u00b7 %s",
          fmt_n(g$deaths), gbp(g$cost), g$policy,
          if (isTRUE(g$faded_out)) paste("outbreak died out in week", g$weeks) else paste(g$weeks, "weeks"))
}

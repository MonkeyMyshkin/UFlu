# SPDX-License-Identifier: GPL-3.0-or-later
# Base-R graphics for the student app (ggplot2 is too heavy for webR).

# Okabe-Ito colour-blind-safe palette
PAL <- c(cases = "#0072B2", infections = "#E69F00", deaths = "#000000",
         lanes = c("#009E73", "#CC79A7", "#56B4E9", "#F0E442"), event = "#D55E00")

alpha <- function(col, a) grDevices::adjustcolor(col, alpha.f = a)

#' Epidemic chart: weekly reported cases (bars), deaths so far (line, right
#' axis) and, underneath, one lane per intervention and event showing when it
#' was in force. `final = TRUE` adds the true weekly infections, which
#' students don't see during the game.
plot_game <- function(game, final = FALSE) {
  sc <- game$scenario
  H <- sc$time$horizon_intervals
  shown <- unlist(sc$surveillance$shown)
  wk <- game_weekly(game)
  n <- nrow(wk)

  lanes <- c(
    stats::setNames(vapply(sc$interventions, `[[`, "", "label"), paste0("policy.", game$iv_ids)),
    stats::setNames(vapply(sc$events, function(e) e$on$title %||% e$id, ""), paste0("event.", game$ev_ids))
  )
  lane_cols <- c(rep_len(PAL[grep("^lanes", names(PAL))], length(game$iv_ids)), rep(PAL[["event"]], length(game$ev_ids)))
  nl <- length(lanes)

  op <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(op))
  graphics::layout(matrix(1:2), heights = c(3.2, 0.32 * nl + 0.75))
  graphics::par(mar = c(0.6, 4.2, 2.2, if ("deaths" %in% shown) 4.2 else 1), mgp = c(2.6, 0.7, 0),
                cex.axis = 0.85, las = 1, xaxs = "i", family = "sans")
  xlim <- c(0.5, H + 0.5)

  cases <- if (n) wk$reported_cases else 0
  infections <- if (n && final) wk$infections else 0
  ymax <- max(c(cases, infections, 10)) * 1.12
  graphics::plot.new()
  graphics::plot.window(xlim = xlim, ylim = c(0, ymax), yaxs = "i")
  graphics::abline(h = pretty(c(0, ymax)), col = "grey90")
  if (n && "reported_cases" %in% shown) {
    graphics::rect(wk$week - 0.4, 0, wk$week + 0.4, wk$reported_cases, col = PAL[["cases"]], border = NA)
  }
  if (n && final) {
    graphics::lines(wk$week, wk$infections, col = PAL[["infections"]], lwd = 2.5)
    graphics::points(wk$week, wk$infections, col = PAL[["infections"]], pch = 16, cex = 0.6)
  }
  graphics::axis(2, col = NA, col.ticks = "grey60")
  graphics::mtext("Cases per week", 2, line = 3, las = 0, cex = 0.85)
  if (!final && n < H) graphics::abline(v = n + 0.5, lty = 2, col = "grey40")
  if (n == 0) {
    graphics::text(mean(xlim), ymax / 2, "No reports yet.\nChoose your measures, then advance a week.", col = "grey35")
  }

  key <- list(labels = character(), col = character(), lwd = numeric(), pch = numeric())
  add_key <- function(label, col, lwd, pch) {
    key$labels <<- c(key$labels, label); key$col <<- c(key$col, col)
    key$lwd <<- c(key$lwd, lwd); key$pch <<- c(key$pch, pch)
  }
  if ("reported_cases" %in% shown) add_key("Reported cases", PAL[["cases"]], NA, 15)
  if (final) add_key("New infections (hidden during the game)", PAL[["infections"]], 2.5, NA)

  if ("deaths" %in% shown) {
    deaths <- if (n) cumsum(wk$deaths_low + wk$deaths_high) else 0
    dmax <- max(c(deaths, 5)) * 1.12
    graphics::par(new = TRUE)
    graphics::plot.window(xlim = xlim, ylim = c(0, dmax), yaxs = "i")
    if (n) graphics::lines(wk$week, deaths, col = PAL[["deaths"]], lwd = 2, type = "s")
    graphics::axis(4, col = NA, col.ticks = "grey60")
    graphics::mtext("Deaths so far", 4, line = 3, las = 0, cex = 0.85)
    add_key("Deaths so far", PAL[["deaths"]], 2, NA)
  }
  if (length(key$labels)) {
    graphics::legend("top", legend = key$labels, col = key$col, lwd = key$lwd, pch = key$pch,
                     pt.cex = 1.6, horiz = TRUE, bty = "n", inset = c(0, -0.13), xpd = NA, cex = 0.8,
                     x.intersp = 0.6, text.width = NA, seg.len = 1.4)
  }

  # Lanes: when each measure and event was in force
  graphics::par(mar = c(3.2, 4.2, 0.4, if ("deaths" %in% shown) 4.2 else 1))
  graphics::plot.new()
  graphics::plot.window(xlim = xlim, ylim = c(nl + 0.5, 0.5), yaxs = "i")
  for (i in seq_len(nl)) {
    graphics::rect(xlim[1], i - 0.42, xlim[2], i + 0.42, col = "grey95", border = NA)
    on <- if (n) which(wk[[names(lanes)[i]]] == 1) else integer()
    if (length(on)) graphics::rect(on - 0.5, i - 0.42, on + 0.5, i + 0.42, col = alpha(lane_cols[i], 0.75), border = NA)
    graphics::text(xlim[1] + 0.15, i, lanes[i], adj = c(0, 0.5), cex = 0.75, col = "grey10")
  }
  if (!final && n < H) graphics::abline(v = n + 0.5, lty = 2, col = "grey40")
  at <- pretty(c(1, H)); at <- at[at >= 1 & at <= H]
  at <- unique(c(1, at, if (H - max(at) >= 3) H))
  graphics::axis(1, at = at, col = NA, col.ticks = "grey60")
  graphics::mtext("Week", 1, line = 2.1, cex = 0.85)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

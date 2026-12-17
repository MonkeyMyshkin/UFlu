# SPDX-License-Identifier: GPL-3.0-or-later
# Class views for the master app (base graphics, readable when projected).
# Colours: Okabe-Ito (colour-blind safe), as in the student app.

OKABE <- c(orange = "#E69F00", sky = "#56B4E9", green = "#009E73", yellow = "#F0E442",
           blue = "#0072B2", vermilion = "#D55E00", purple = "#CC79A7", black = "#000000")
EX_PAL <- unname(OKABE[c("orange", "sky", "green", "purple", "blue", "yellow", "vermilion")])
STUDENT_COL <- "#000000"
HILITE <- OKABE[["vermilion"]]

alpha <- function(col, a) grDevices::adjustcolor(col, alpha.f = a)

# Deaths and costs span orders of magnitude: plot on log scales.
scatter_x <- function(deaths) log10(pmax(deaths, 0) + 1)
scatter_y <- function(cost) log10(pmax(cost, 1e5))
inv_x <- function(x) pmax(10^x - 1, 0)
inv_y <- function(y) 10^y
# Cost axis labels; the lowest tick is the floor of the log scale.
cost_labels <- function(t) ifelse(t <= 1e5, "\u2264 \u00a3100k", gbp(t))

log_ticks <- function(lo, hi, base = c(1, 2, 5)) {
  t <- as.vector(outer(base, 10^(floor(lo):ceiling(hi))))
  t[t >= 10^lo * 0.999 & t <= 10^hi * 1.001]
}

base_par <- function(...) {
  graphics::par(mar = c(4.2, 5.2, 2.8, 1), mgp = c(3, 0.8, 0), las = 1, cex = 1.15,
                cex.axis = 0.9, family = "sans", ...)
}

empty_plot <- function(msg) {
  op <- graphics::par(mar = c(0, 0, 0, 0)); on.exit(graphics::par(op))
  graphics::plot.new()
  graphics::text(0.5, 0.5, msg, col = "grey40", cex = 1.3)
}

ex_colours <- function(ex) stats::setNames(rep_len(EX_PAL, length(ex$res)), names(ex$res))

# ---- deaths vs cost --------------------------------------------------------

#' Each student game is a point; exemplar replicates are faint clouds behind.
#' Ringed points are the best trade-offs (no game beat them on both).
plot_scatter <- function(games, ex = NULL, show_ex = TRUE, selected_id = NULL, show_front = TRUE) {
  has_g <- !is.null(games) && nrow(games) > 0
  show_ex <- show_ex && !is.null(ex)
  if (!has_g && !show_ex) return(empty_plot("No results yet"))
  d <- c(if (has_g) games$deaths, if (show_ex) unlist(lapply(ex$res, function(r) r$summary$deaths)))
  k <- c(if (has_g) games$cost, if (show_ex) unlist(lapply(ex$res, function(r) r$summary$cost_total)))
  xr <- range(scatter_x(d)); yr <- range(scatter_y(k))
  xr <- xr + c(-0.05, 0.08) * max(diff(xr), 1); yr <- yr + c(-0.05, 0.08) * max(diff(yr), 0.5)
  xr[1] <- max(xr[1], -0.08)

  op <- base_par(); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(xr, yr)
  xt <- c(0, log_ticks(0, xr[2], c(1, 3)))
  xt <- xt[scatter_x(xt) >= xr[1] & scatter_x(xt) <= xr[2]]
  yt <- log_ticks(yr[1], yr[2], if (diff(yr) > 2) c(1, 3) else c(1, 2, 5))
  graphics::abline(v = scatter_x(xt), h = scatter_y(yt), col = "grey92")
  graphics::axis(1, at = scatter_x(xt), labels = fmt_n(xt), col = NA, col.ticks = "grey60")
  graphics::axis(2, at = scatter_y(yt), labels = cost_labels(yt), col = NA, col.ticks = "grey60")
  graphics::title(xlab = "Deaths", ylab = "")
  graphics::mtext("Total cost", 2, line = 4.2, las = 0, cex = 1.15)

  key <- list(lab = character(), col = character(), pch = numeric(), bg = character())
  if (show_ex) {
    cols <- ex_colours(ex)
    a <- if (ex$n > 300) 0.10 else 0.2
    for (id in names(ex$res)) {
      s <- ex$res[[id]]$summary
      graphics::points(scatter_x(s$deaths), scatter_y(s$cost_total), pch = 16, cex = 0.55, col = alpha(cols[[id]], a))
    }
    for (id in names(ex$res)) {   # medians on top of every cloud
      s <- ex$res[[id]]$summary
      graphics::points(scatter_x(stats::median(s$deaths)), scatter_y(stats::median(s$cost_total)),
                       pch = 23, cex = 2, bg = cols[[id]], col = "white", lwd = 1.5)
    }
    key$lab <- c(key$lab, ex$labels[names(ex$res)]); key$col <- c(key$col, rep("white", length(cols)))
    key$pch <- c(key$pch, rep(23, length(cols))); key$bg <- c(key$bg, cols)
  }
  if (has_g) {
    a <- if (nrow(games) > 60) 0.55 else 0.8
    gx <- scatter_x(games$deaths); gy <- scatter_y(games$cost)
    graphics::points(gx, gy, pch = 21, cex = 1.7, bg = alpha(STUDENT_COL, a), col = "white", lwd = 1)
    if (show_front && nrow(games) >= 3) {
      f <- pareto_front(games$deaths, games$cost)
      graphics::points(gx[f], gy[f], pch = 1, cex = 2.8, lwd = 2.2, col = OKABE[["green"]])
    }
    key$lab <- c(key$lab, "A student\u2019s game"); key$col <- c(key$col, "white"); key$pch <- c(key$pch, 21); key$bg <- c(key$bg, STUDENT_COL)
    if (show_front && nrow(games) >= 3) {
      key$lab <- c(key$lab, "Best trade-offs"); key$col <- c(key$col, OKABE[["green"]]); key$pch <- c(key$pch, 1); key$bg <- c(key$bg, NA)
    }
    if (!is.null(selected_id) && selected_id %in% games$id) {
      g <- games[games$id == selected_id, ]
      graphics::points(scatter_x(g$deaths), scatter_y(g$cost), pch = 21, cex = 3.2, lwd = 3, col = HILITE)
      graphics::text(scatter_x(g$deaths), scatter_y(g$cost), g$nickname, pos = 4, offset = 1.2,
                     col = HILITE, font = 2, cex = 1.1)
    }
  }
  if (length(key$lab)) {
    graphics::legend("bottomright", legend = key$lab, pch = key$pch, pt.bg = key$bg, col = key$col,
                     pt.cex = 1.5, pt.lwd = 2, bty = "o", box.col = NA, cex = 0.78, inset = c(0.005, 0.01),
                     bg = alpha("white", 0.85))
  }
  invisible(NULL)
}

# ---- epidemic curves -------------------------------------------------------

weekly_matrix <- function(cg, games, what = "reported_cases", H) {
  m <- matrix(NA_real_, nrow(games), H)
  for (i in seq_len(nrow(games))) {
    v <- as.numeric(unlist(cg$payloads[[as.character(games$id[i])]]$weekly[[what]]))
    m[i, seq_along(v)] <- v
  }
  fill_after_end(m)
}

band_quantiles <- function(m) {
  apply(m, 2, stats::quantile, probs = c(0.05, 0.25, 0.5, 0.75, 0.95), na.rm = TRUE, names = FALSE)
}

#' Every student's weekly curve, faint, with the class median on top.
plot_curves <- function(cg, games, H, what = "reported_cases", selected_id = NULL) {
  if (is.null(games) || !nrow(games)) return(empty_plot("No results yet"))
  m <- weekly_matrix(cg, games, what, H)
  ylab <- c(reported_cases = "Reported cases per week", true_cases = "Cases per week (true)",
            infections = "New infections per week", deaths = "Deaths per week")[[what]]
  op <- base_par(); on.exit(graphics::par(op))
  ymax <- max(c(m, 10), na.rm = TRUE) * 1.08
  graphics::plot.new(); graphics::plot.window(c(1, H), c(0, ymax), yaxs = "i")
  graphics::abline(h = pretty(c(0, ymax)), col = "grey92")
  a <- if (nrow(m) > 60) 0.15 else 0.3
  for (i in seq_len(nrow(m))) graphics::lines(seq_len(H), m[i, ], col = alpha(OKABE[["blue"]], a), lwd = 1.5)
  if (nrow(m) >= 3) graphics::lines(seq_len(H), apply(m, 2, stats::median), lwd = 4, col = OKABE[["black"]])
  if (!is.null(selected_id) && selected_id %in% games$id) {
    i <- which(games$id == selected_id)
    graphics::lines(seq_len(H), m[i, ], lwd = 4, col = HILITE)
  }
  graphics::axis(1, at = unique(c(1, pretty(c(1, H)), H)), col = NA, col.ticks = "grey60")
  graphics::axis(2, col = NA, col.ticks = "grey60", labels = fmt_n(pretty(c(0, ymax))), at = pretty(c(0, ymax)))
  graphics::title(xlab = "Week")
  graphics::mtext(ylab, 2, line = 4.2, las = 0, cex = 1.15)
  graphics::legend("topright", c("One student\u2019s game", if (nrow(m) >= 3) "Class median",
                                 if (!is.null(selected_id)) "Selected student"),
                   col = c(alpha(OKABE[["blue"]], 0.6), if (nrow(m) >= 3) "black", if (!is.null(selected_id)) HILITE),
                   lwd = c(1.5, if (nrow(m) >= 3) 4, if (!is.null(selected_id)) 4), bty = "n", cex = 0.85)
}

# ---- policy timeline -------------------------------------------------------

# Order games so similar policies sit together: by when each measure
# (most expensive first) was first used, then by how long.
timeline_order <- function(games, cg) {
  ivs <- cg$iv[order(-cg$iv_cost)]
  keys <- lapply(ivs, function(x) { f <- games[[paste0("first_", x)]]; ifelse(is.na(f), 99L, f) })
  keys <- c(keys, lapply(ivs, function(x) -games[[paste0("weeks_", x)]]), list(games$id))
  do.call(order, unname(keys))
}

#' One row per game, one column per week; colour shows which measures were in
#' force. Returns the game ids in row order (top to bottom), for clicks.
plot_timeline <- function(cg, games, H, selected_id = NULL) {
  if (is.null(games) || !nrow(games)) { empty_plot("No results yet"); return(invisible(integer())) }
  K <- length(cg$iv)
  o <- timeline_order(games, cg)
  g <- games[o, ]
  n <- nrow(g)
  code <- matrix(NA_integer_, n, H)   # NA = game over
  for (i in seq_len(n)) {
    ch <- cg$payloads[[as.character(g$id[i])]]$choices
    w <- g$weeks[i]
    v <- integer(w)
    for (k in seq_len(K)) v <- v + as.integer(unlist(ch[[cg$iv[k]]]))[seq_len(w)] * 2L^(k - 1L)
    code[i, seq_len(w)] <- v
  }
  combos <- 0:(2^K - 1)
  combo_lab <- vapply(combos, function(cmb) {
    on <- cg$iv_labels[bitwAnd(cmb, 2^(seq_len(K) - 1)) > 0]
    if (!length(on)) "None" else paste(on, collapse = " + ")
  }, "")
  pal <- c("grey93", rep_len(unname(OKABE[c("green", "purple", "blue", "orange", "sky", "vermilion", "yellow")]), length(combos) - 1))
  used <- sort(unique(stats::na.omit(as.vector(code))))

  op <- base_par(mar = c(4.2, 1, 3, 1)); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(c(0.5, H + 0.5), c(n + 0.5, 0.5), xaxs = "i", yaxs = "i")
  gap <- if (n > 40) 0 else 0.08
  for (i in seq_len(n)) {
    v <- code[i, ]
    ok <- which(!is.na(v))
    graphics::rect(ok - 0.5, i - 0.5 + gap, ok + 0.5, i + 0.5 - gap, col = pal[v[ok] + 1], border = NA)
    if (g$faded_out[i] && g$weeks[i] <= H - 3) {
      graphics::text(g$weeks[i] + 0.9, i, "died out", adj = c(0, 0.5), cex = if (n > 40) 0.45 else 0.65, col = "grey45")
    }
  }
  if (!is.null(selected_id) && selected_id %in% g$id) {
    i <- which(g$id == selected_id)
    graphics::rect(0.5, i - 0.5, H + 0.5, i + 0.5, border = HILITE, lwd = 3)
    graphics::text(H + 0.4, i, g$nickname[i], adj = c(1, 0.5), col = HILITE, font = 2, cex = 0.85)
  }
  graphics::axis(1, at = unique(c(1, pretty(c(1, H)), H)), col = NA, col.ticks = "grey60")
  graphics::title(xlab = "Week")
  # Legend just above the plot region, whatever the number of rows
  y_top <- graphics::grconvertY(graphics::grconvertY(0.5, "user", "inches") + 0.28, "inches", "user")
  graphics::legend(x = (H + 1) / 2, y = y_top, legend = combo_lab[used + 1], fill = pal[used + 1], border = NA,
                   horiz = TRUE, bty = "n", xjust = 0.5, yjust = 0.5, xpd = NA, cex = 0.85)
  invisible(g$id)
}

# ---- distributions ---------------------------------------------------------

# Stacked dot plot of one variable: easier to read than a histogram for 25-100 games.
dot_stack <- function(x, xlab, fmt, log = FALSE, selected = NULL, bins = 28) {
  tx <- if (log) scatter_x(x) else x
  r <- range(tx); if (diff(r) == 0) r <- r + c(-1, 1)
  br <- seq(r[1], r[2], length.out = bins + 1)
  b <- cut(tx, br, include.lowest = TRUE, labels = FALSE)
  h <- stats::ave(seq_along(b), b, FUN = seq_along)
  mid <- (br[-1] + br[-length(br)]) / 2
  graphics::plot.new(); graphics::plot.window(r + c(-0.03, 0.03) * diff(r), c(0.4, max(c(h, 6)) + 0.6))
  cex <- if (max(h) > 15) 1.1 else 1.6
  graphics::points(mid[b], h, pch = 21, bg = alpha(STUDENT_COL, 0.75), col = "white", cex = cex)
  if (!is.null(selected)) graphics::points(mid[b][selected], h[selected], pch = 21, bg = HILITE, col = "white", cex = cex * 1.3)
  graphics::abline(v = if (log) scatter_x(stats::median(x)) else stats::median(x), lty = 2, col = "grey40")
  at <- if (log) { t <- c(0, log_ticks(0, r[2], c(1, 3))); scatter_x(t) } else pretty(r)
  lab <- if (log) fmt(inv_x(at)) else fmt(at)
  graphics::axis(1, at = at, labels = lab, col = NA, col.ticks = "grey60")
  graphics::title(xlab = xlab)
}

plot_distributions <- function(games, selected_id = NULL) {
  if (is.null(games) || !nrow(games)) return(empty_plot("No results yet"))
  sel <- if (!is.null(selected_id)) which(games$id == selected_id)
  op <- base_par(mfrow = c(1, 3), mar = c(4.5, 1, 2.6, 1)); on.exit(graphics::par(op))
  dot_stack(games$deaths, "Deaths", fmt_n, selected = sel)
  graphics::title(main = sprintf("Median %s deaths", fmt_n(stats::median(games$deaths))), font.main = 1, cex.main = 1)
  dot_stack(games$cost, "Total cost", gbp, selected = sel)
  graphics::title(main = sprintf("Median %s", gbp(stats::median(games$cost))), font.main = 1, cex.main = 1)
  dot_stack(games$cases, "Cases", fmt_n, selected = sel)
  graphics::title(main = sprintf("Died out early in %d of %d games", sum(games$faded_out), nrow(games)),
                  font.main = 1, cex.main = 1)
}

# ---- chance: exemplar replicates ------------------------------------------

#' Fan chart per exemplar (median, 50% and 90% of replicates), plus the
#' class's own games for comparison.
plot_fans <- function(ex, cg = NULL, games = NULL, H, what = "reported_cases") {
  panels <- lapply(ex$res, function(r) fill_after_end(r[[what]]))
  labs <- ex$labels[names(ex$res)]
  fo <- vapply(ex$res, function(r) mean(r$summary$faded_out), numeric(1))
  cols <- ex_colours(ex)
  if (!is.null(games) && nrow(games) >= 3) {
    panels$class <- weekly_matrix(cg, games, what, H)
    labs <- c(labs, class = sprintf("This class (%d games)", nrow(games)))
    fo <- c(fo, class = mean(games$faded_out)); cols <- c(cols, class = STUDENT_COL)
  }
  qs <- lapply(panels, band_quantiles)
  ymax <- max(c(unlist(lapply(qs, function(q) q[5, ])), 10)) * 1.05
  np <- length(panels); nc <- if (np > 4) 3 else 2; nr <- ceiling(np / nc)
  op <- base_par(mfrow = c(nr, nc), mar = c(3.2, 4.6, 3.8, 0.8), cex = 1); on.exit(graphics::par(op))
  for (id in names(panels)) {
    q <- qs[[id]]
    graphics::plot.new(); graphics::plot.window(c(1, H), c(0, ymax), yaxs = "i")
    graphics::abline(h = pretty(c(0, ymax)), col = "grey92")
    graphics::polygon(c(1:H, H:1), c(q[1, ], rev(q[5, ])), col = alpha(cols[[id]], 0.25), border = NA)
    graphics::polygon(c(1:H, H:1), c(q[2, ], rev(q[4, ])), col = alpha(cols[[id]], 0.5), border = NA)
    graphics::lines(1:H, q[3, ], lwd = 3, col = if (id == "class") "black" else grDevices::adjustcolor(cols[[id]], 0.6, 0.6, 0.6))
    graphics::axis(1, at = unique(c(1, pretty(c(1, H)), H)), col = NA, col.ticks = "grey60", cex.axis = 0.85)
    graphics::axis(2, at = pretty(c(0, ymax)), labels = fmt_n(pretty(c(0, ymax))), col = NA, col.ticks = "grey60", cex.axis = 0.85)
    graphics::title(main = paste(strwrap(labs[[id]], 40)[1:min(2, length(strwrap(labs[[id]], 40)))], collapse = "\n"),
                    font.main = 2, cex.main = 0.9, line = 1.5)
    graphics::mtext(sprintf("died out early: %d%%", round(100 * fo[[id]])), 3, line = 0.4, cex = 0.8, col = "grey30")
  }
  graphics::mtext(c(reported_cases = "Reported cases per week", true_cases = "Cases per week", deaths = "Deaths per week")[[what]],
                  side = 1, outer = TRUE, line = -1, cex = 0.8, col = "grey30")
}

#' Outcomes of each exemplar's replicates (faint dots and a box), with the
#' class's games on the top row.
plot_ex_outcomes <- function(ex, games = NULL, metric = c("deaths", "cost")) {
  metric <- match.arg(metric)
  col_sum <- if (metric == "deaths") "deaths" else "cost_total"
  tf <- if (metric == "deaths") scatter_x else scatter_y
  vals <- lapply(ex$res, function(r) r$summary[[col_sum]])
  labs <- ex$labels[names(ex$res)]
  cols <- ex_colours(ex)
  has_g <- !is.null(games) && nrow(games) > 0
  if (has_g) {
    vals <- c(list(class = games[[metric]]), vals); labs <- c(class = "This class", labs); cols <- c(class = STUDENT_COL, cols)
  }
  n <- length(vals)
  r <- range(tf(unlist(vals)))
  r <- r + c(-0.03, 0.05) * max(diff(r), 0.5)
  op <- base_par(mar = c(4.2, 16, 1, 1)); on.exit(graphics::par(op))
  graphics::plot.new(); graphics::plot.window(r, c(n + 0.6, 0.4), yaxs = "i")
  if (metric == "deaths") { t <- c(0, log_ticks(0, r[2], c(1, 3))); at <- tf(t); lab <- fmt_n(t) }
  else { t <- log_ticks(r[1], r[2], c(1, 3)); at <- tf(t); lab <- cost_labels(t) }
  keep <- at >= r[1] & at <= r[2]
  graphics::abline(v = at[keep], col = "grey92")
  graphics::axis(1, at = at[keep], labels = lab[keep], col = NA, col.ticks = "grey60")
  graphics::title(xlab = if (metric == "deaths") "Deaths" else "Total cost")
  set.seed(1)
  for (i in seq_len(n)) {
    x <- tf(vals[[i]])
    jit <- stats::runif(length(x), -0.28, 0.28)
    big <- names(vals)[i] == "class"
    graphics::points(x, i + jit, pch = if (big) 21 else 16, cex = if (big) 1.5 else 0.5,
                     col = if (big) "white" else alpha(cols[[i]], 0.25), bg = if (big) alpha(STUDENT_COL, 0.8))
    q <- stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
    graphics::rect(q[1], i - 0.32, q[3], i + 0.32, border = "grey20", lwd = 1.5)
    graphics::segments(q[2], i - 0.32, q[2], i + 0.32, lwd = 3)
  }
  graphics::axis(2, at = seq_len(n), labels = vapply(labs, function(s) paste(strwrap(s, 30), collapse = "\n"), ""),
                 tick = FALSE, cex.axis = 0.8, font = 1)
}

#' "How much was luck?": a student's choices replayed many times.
plot_luck <- function(rep, g) {
  s <- rep$summary
  op <- base_par(mfrow = c(1, 2), mar = c(4.5, 4.5, 2.2, 1), oma = c(0, 0, 3.2, 0)); on.exit(graphics::par(op))
  one <- function(x, actual, xlab, fmt, log) {
    tx <- if (log) scatter_y(x) else scatter_x(x)
    ta <- if (log) scatter_y(actual) else scatter_x(actual)
    br <- pretty(range(c(tx, ta)), 24)
    h <- graphics::hist(tx, breaks = br, plot = FALSE)
    graphics::plot.new(); graphics::plot.window(range(br), c(0, max(h$counts) * 1.1), yaxs = "i")
    graphics::rect(br[-length(br)], 0, br[-1], h$counts, col = alpha(OKABE[["blue"]], 0.55), border = "white")
    graphics::abline(v = ta, col = HILITE, lwd = 4)
    t <- if (log) log_ticks(min(br), max(br), c(1, 3)) else c(0, log_ticks(0, max(br), c(1, 3)))
    at <- if (log) scatter_y(t) else scatter_x(t)
    keep <- at >= min(br) & at <= max(br)
    graphics::axis(1, at = at[keep], labels = fmt(t[keep]), col = NA, col.ticks = "grey60")
    graphics::axis(2, col = NA, col.ticks = "grey60")
    graphics::title(xlab = xlab, ylab = "Replays")
    better <- mean(x < actual); worse <- mean(x > actual)
    graphics::title(main = sprintf("%d%% of replays did better, %d%% worse", round(100 * better), round(100 * worse)),
                    font.main = 1, cex.main = 0.95, line = 0.6)
  }
  one(s$deaths, g$deaths, "Deaths", fmt_n, FALSE)
  one(s$cost_total, g$cost, "Total cost", cost_labels, TRUE)
  graphics::mtext(sprintf("%s\u2019s choices, replayed %d times with different luck", g$nickname, nrow(s)),
                  side = 3, outer = TRUE, line = 1.6, cex = 1.15, font = 2)
  graphics::mtext(sprintf("Red line: what actually happened. The outbreak died out early in %d%% of replays.",
                          round(100 * mean(s$faded_out))), side = 3, outer = TRUE, line = 0.2, cex = 0.95)
}

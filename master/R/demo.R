# SPDX-License-Identifier: GPL-3.0-or-later
# A simulated class, for rehearsing with the master app (and for tests):
# n students with a spread of plausible strategies, played by the engine.

nickname_lists <- function(path = Sys.getenv("UFLU_NICKNAMES", file.path("..", "shared", "nicknames.json"))) {
  jsonlite::fromJSON(path)
}

random_nicknames <- function(n, lists = nickname_lists()) {
  out <- character()
  while (length(out) < n) {
    out <- unique(c(out, paste(sample(lists$adjectives, 1), sample(lists$animals, 1))))
  }
  out
}

# A random but sensible-looking choices matrix (weeks x interventions).
random_strategy <- function(sc) {
  H <- sc$time$horizon_intervals
  iv <- vapply(sc$interventions, `[[`, "", "id")
  m <- matrix(FALSE, H, length(iv), dimnames = list(NULL, iv))
  style <- sample(c("nothing", "one", "one", "both", "both", "stop_start"), 1)
  span <- function() { a <- sample(2:14, 1); b <- min(H, a + sample(2:14, 1)); a:b }
  if (style == "one") m[span(), sample(iv, 1)] <- TRUE
  if (style == "both") for (x in iv) m[span(), x] <- TRUE
  if (style == "stop_start") {
    x <- sample(iv, 1); a <- sample(2:8, 1)
    m[a:(a + 3), x] <- TRUE; m[(a + 7):min(H, a + 12), x] <- TRUE
  }
  m
}

# Payload JSON texts for a simulated class (as the student app sends them).
demo_payloads <- function(sc, code, n = 30, seed = 1, nicknames = NULL) {
  set.seed(seed)
  nicks <- nicknames %||% random_nicknames(n)
  vapply(seq_len(n), function(i) {
    g <- uflusim::game_play_choices(sc, random_strategy(sc), seed = sample.int(1e6, 1))
    p <- uflusim::game_payload(g, session = code, nickname = nicks[i], play_number = 1L)
    p$client_version <- "demo"; p$submitted_at <- now_utc()
    p$join_route <- sample(c("qr", "code", "link"), 1); p$device <- sample(c("phone", "laptop"), 1)
    as.character(jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA, null = "null", na = "null"))
  }, "")
}
